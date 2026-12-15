# Adversarial Review — Python Layer (MCP server + data-generator scripts)

- Date: 2026-12-14
- Reviewer: Hermes subagent (read-only static review; no repo code executed)
- Scope: `mcp/kb_mcp_server.py` (current on-disk content incl. uncommitted working-tree changes), `mcp/test_kb_mcp_server.py`, `scripts/kb_data_generator.py`, `scripts/kb_data_generator_simple.py`, `scripts/kb_openai_generator.py`
- Method: static reading only; `git --no-pager diff mcp/kb_mcp_server.py` reviewed to isolate the uncommitted hardening pass (added `_validate_symbol` + `_elisp_string`, replaced quote-interpolation with `(intern "…")`).

## Severity tally

| Severity | Count |
|----------|-------|
| HIGH     | 3     |
| MEDIUM   | 5     |
| LOW      | 3     |
| NOTE     | 1     |

Positives noted up front: no hardcoded secrets or tokens anywhere in the reviewed files (`OPENAI_API_KEY` is env-only and never printed/logged); subprocess uses an argv list (no shell, so no shell metacharacter injection); the uncommitted diff genuinely closes the string-interpolation elisp injection for subject/predicate/object/microtheory; `subprocess.run` has a 30s timeout.

---

## HIGH

### H1. `certainty` argument is interpolated into Emacs Lisp with no validation or type check — arbitrary elisp/code injection through `kb_assert`

- Location: `mcp/kb_mcp_server.py:124-141` (builder, interpolation at line 140), `:433-437` (manual handler), `:512-517` (SDK handler); schema advertises `"type": "number"` at `:357` and `:481`.
- Issue: The new hardening pass validates every *string* argument via `_validate_symbol`, but `certainty` bypasses it entirely. It flows from JSON-RPC `arguments.get("certainty", 0.9)` straight into an f-string spliced into elisp source. The manual server performs no schema enforcement at all; even in SDK mode `inputSchema` is advisory unless the client validates, and Python's `json.loads` accepts any JSON value including strings where the schema says number.
- Impact: A malicious or prompt-injected LLM client sends `{"name": "kb_assert", "arguments": {"subject": "a", "predicate": "b", "object": "c", "certainty": "0.9) (message \"pwned\") ((prin1"}}` and gets arbitrary Emacs Lisp evaluation inside the `emacs --batch` process (read/write/delete anything on the host, exfiltrate via stdout returned to the client). This is the primary untrusted-input boundary, so this is the worst hole in the layer. No range check either (schema claims 0.0–1.0).
- Evidence:
  ```python
  f" (kb-object (intern {object_lit}))"
  f" (kb-mt {mt_arg}))"
  f" (prin1 (kb-assert kb-subject kb-predicate kb-object"
  f" {certainty} nil kb-mt)))"
  ```
  ```python
  def _handle_assert(self, args: Dict) -> Dict:
      return self.kb.assert_fact(
          args["subject"], args["predicate"], args["object"],
          args.get("certainty", 0.9), args.get("microtheory")
      )
  ```
- Remediation: Coerce and bound in one place, e.g. `certainty = float(certainty)` inside `assert_fact` (rejects strings/containers with `ValueError`/`TypeError`), then `if not (0.0 <= certainty <= 1.0): raise ValueError`, and re-emit as `repr(float(certainty))` or embed via the same strict literal path. Never interpolate the raw argument.
- Test idea: `kb.assert_fact("a", "b", "c", certainty='0.9) (message "pwned") ((prin1')` must raise `ValueError`, and `certainty="0.5"` (string), `True`, `1.5`, `float("nan")` must all be rejected; add an equivalent `TestInjectionRejected` case mirroring the existing subject/predicate tests.

### H2. Server is stateless per call — `kb_assert` reports success for facts that are silently discarded; every query/reason runs against an empty KB

- Location: `mcp/kb_mcp_server.py:82-89` (`_run_elisp` always runs `(kb-init)` before the op), `:184-192` (`assert_fact` returns `"success": "Error" not in result`); corroborated by `lisp/kb-advanced-system.el:55-61` (`kb-init` calls `kb-clear` and loads no persisted state; no auto-save is enabled by `kb-init`).
- Issue: Each tool call spawns a fresh `emacs --batch`, which clears the KB (`kb-init` → `kb-clear`), performs exactly one operation, prints, and exits. Nothing is saved between calls (`kb-save`/`kb-auto-save-enable` exist in elisp but are never invoked). So a fact asserted via `kb_assert` is destroyed when that subprocess exits; the next `kb_query`/`kb_reason` sees only the default examples `kb-init` seeds.
- Impact: Core correctness failure at the trust boundary: the LLM is told `{"success": true, ...}` for an assert that has no lasting effect, and subsequent queries return `count: 0`, leading the model to conclude its own assertions failed or the KB is empty. The advertised tool contract ("Assert a new fact into the knowledge base", then "Query facts") is unfulfillable. Also means `kb_status`/`kb_reason` never reflect prior calls.
- Evidence:
  ```python
  cmd = [
      "emacs", "--batch",
      ...
      "--eval", "(require 'kb-advanced-system)",
      "--eval", "(kb-init)",
      "--eval", elisp_code,
  ]
  ```
  ```python
  "success": "Error" not in result,
  ```
- Remediation: Make persistence explicit: either (a) run a long-lived `emacs` process and stream commands over its stdin, or (b) after each mutating call `kb-save` to a fixed server-side path and have every call `kb-load` that path instead of bare `kb-init` (and stop reporting `success` without verifying the fact round-trips via a follow-up query).
- Test idea: Integration test (marked slow/optional since it needs emacs): assert a fact via the server, then query it in a second call and expect it present; unit-test that `assert_fact` only returns success after a read-back verification.

### H3. `scripts/kb_data_generator.py` embeds untrusted LLM-extracted strings into elisp source with no escaping — code injection into generated `.el` files that the KB then loads

- Location: `scripts/kb_data_generator.py:155-187` (`format_elisp_fact`), `:189-203` (`format_elisp_temporal_fact`), `:205-226` (`format_elisp_event`), `:245-249` (raw `--microtheory` interpolation), called from `:251-270`.
- Issue: Subject and predicate are always emitted as bare quoted symbols (`'{fact.subject}`); object is emitted as `'obj` when `str(...).isalnum()` else as `"{fact.object}"` with **no** escaping of `"` or `\`; temporal `valid_from/valid_to` and event `time`/property values are spliced into `"..."` raw; event property *keys* and participants are spliced raw. All of these originate from model output over attacker-influenced text (`--text`/`--file`), i.e. prompt-injectable content. The generated file is elisp that starts with `(require 'kb-advanced-system)` and is meant to be loaded into Emacs.
- Impact: Any extracted string containing a quote, paren, or `" (message ...)` shape breaks out of the literal and injects arbitrary elisp that executes when the generated file is loaded — full code execution in the Emacs session (and whatever credentials/files it can reach). The `isalnum()` guard only decides quote-vs-symbol form; neither branch sanitizes.
- Evidence:
  ```python
  if fact.object.replace("_", "").replace("-", "").isalnum():
      obj_str = f"'{fact.object}"
  else:
      obj_str = f'"{fact.object}"'
  ...
  assertion = f"(kb-assert '{fact.subject} '{fact.predicate} {obj_str}"
  ```
  ```python
  if isinstance(value, str):
      assertion += f' :{key} "{value}"'
  else:
      assertion += f" :{key} {value}"
  ```
- Remediation: Validate every generated symbol against `^[A-Za-z0-9_-]+$` (or `intern`-quote a JSON-escaped string literal as the MCP server now does) and escape all double-quoted insertions (`json.dumps(..., ensure_ascii=True)`); reject or sanitize property keys; reject the whole fact instead of emitting broken elisp.
- Test idea: Unit-test `format_elisp_fact` with `object='x" (message "pwned')`, `subject="a) (evil)"`, and a property value containing a quote; assert the output re-reads as a single well-formed form with no extra top-level forms (e.g. count `(` balance / parse with an elisp reader in a test harness).

---

## MEDIUM

### M1. Same unescaped-LLM-output → elisp injection class in `scripts/kb_openai_generator.py`

- Location: `scripts/kb_openai_generator.py:72-78` (`format_elisp_fact`), `:88-94` (raw `--microtheory`).
- Issue: All three LLM-controlled fields are emitted as bare `'sym` with zero validation or escaping; the pydantic model only constrains `certainty` range, and the prompt's "use underscores" is a suggestion, not enforcement. `--microtheory` (CLI) is interpolated unquoted and unvalidated.
- Impact: Same as H3 — injected elisp executes when the generated file is loaded into Emacs; here the source is OpenAI output over arbitrary input text.
- Evidence:
  ```python
  assertion = f"(kb-assert '{fact.subject} '{fact.predicate} '{fact.object}"
  if fact.certainty != 0.9:
      assertion += f" {fact.certainty}"
  ```
- Remediation: Same as H3: symbol-charset validation + JSON-escaped string literals; validate `--microtheory`.
- Test idea: Parametrized test feeding malicious subject/predicate/object strings; assert generated text contains no unescaped quotes/parens outside the intended single form.

### M2. Same injection class in `scripts/kb_data_generator_simple.py` — regex captures arbitrary text into `'sym` positions

- Location: `scripts/kb_data_generator_simple.py:72-98` (`format_elisp_fact`), `:116-121` and `:138-140` (raw `--microtheory`), captures at `:39-68`.
- Issue: `subject` is `\w+`-based (mostly safe), but `location`, `workplace`, `creation`, `award` come from `([^,\.]+?)` — any text except commas/periods, including `'`, `"`, `(`, `)` — and are emitted as `'{value}`. Only spaces are converted to underscores.
- Impact: A crafted input file (e.g. "X was born in Athens) (message \"pwned\")(" ) yields generated elisp that injects code when loaded. Lower likelihood than M1/H3 (attacker must supply the input file), hence MEDIUM.
- Evidence:
  ```python
  born_pattern = r'(\w+(?:\s+\w+)*)\s+(?:was\s+)?born\s+in\s+([^,\.]+?)(?:\s+in\s+(\d{4}))?[,\.]'
  ...
  location = match.group(2).strip().replace(" ", "_")
  ...
  assertion = f"(kb-assert '{fact.subject} '{fact.predicate} {obj_str}"
  ```
- Remediation: Filter captured values through a symbol-safety regex before formatting; drop facts with unsafe chars instead of emitting them.
- Test idea: Feed `born_pattern` a location containing `)` and `'`; assert the emitted assertion is either absent or safe (round-trip through an elisp reader).

### M3. Fail-open subprocess handling: exit status ignored, stderr discarded, error strings flow back to the client as if they were data

- Location: `mcp/kb_mcp_server.py:91-107` (`_run_elisp`), `:157-173` (query error path), `:190` (assert success check).
- Issue: `subprocess.run(...)`'s `returncode` is never checked and `result.stderr` is never surfaced. On timeout or any exception, `_run_elisp` returns `"Error: ..."` as an ordinary string. In `query`, `_parse_lisp_value` turns that string into an atom, so the response is `{"results": "Error: Emacs execution timed out", "count": 30, "grounded": true}` — an error reported as a grounded fact with a nonsense count (length of the string). In `assert_fact`, `"Error" not in result` misses elisp failures whose messages lack the substring "Error" (e.g. `void-function`, `wrong-number-of-arguments`, or a nonzero exit with empty stdout), which are then reported `"success": true`.
- Impact: The LLM cannot distinguish KB emptiness from backend failure; timeouts/crashes are silently laundered into plausible-looking "facts" or successes. Also hampers debugging (stderr, where Emacs prints real errors, is dropped).
- Evidence:
  ```python
  result = subprocess.run(cmd, capture_output=True, text=True, timeout=30)
  ...
  except subprocess.TimeoutExpired:
      return "Error: Emacs execution timed out"
  except Exception as e:
      return f"Error: {str(e)}"
  ```
  ```python
  "success": "Error" not in result,
  ```
- Remediation: Check `returncode != 0` and/or empty stdout as failure; raise or return an explicit error object (`{"error": ..., "stderr": tail}`) instead of a string that downstream code parses as a value; make `assert_fact` success depend on returncode + verification, not substring matching.
- Test idea: With `subprocess.run` stubbed to return `returncode=1, stdout="", stderr="void-function kb-assert"`, assert `query` returns an error envelope (not `grounded: true`) and `assert_fact` returns `success: false`.

### M4. Manual JSON-RPC server violates the protocol: unsolicited response, responses to notifications, no `ping`/`initialized`/version negotiation

- Location: `mcp/kb_mcp_server.py:286-312` (`run`: sends an `initialize` **response** with `id: 0` before any request arrives; generic `except` answers everything else), `:314-328` (only `initialize` handled), `:423-428` (every other method — including notifications like `notifications/initialized` and `ping` — gets an error response with `id: null`).
- Issue: JSON-RPC 2.0 requires responses only to requests and forbids any response to notifications; MCP requires handling `notifications/initialized` (no reply) and `ping` (empty result). Also `protocolVersion` is never negotiated (hardcoded `2024-11-05` regardless of client), and `json.loads` here accepts non-standard `NaN`/`Infinity` literals. If a client sends a JSON *batch* (array), `.get` raises and the server replies with a single `id: null` error instead of a batch array.
- Impact: Spec-conformant MCP clients may treat the unsolicited `id: 0` response or error replies to notifications as protocol corruption and tear down the session; `ping` failures break liveness checks. Interop risk is the main harm rather than direct security.
- Evidence:
  ```python
  def run(self):
      self._send({
          "jsonrpc": "2.0",
          "id": 0,
          "result": { "protocolVersion": "2024-11-05", ... }
      })
  ```
  ```python
  else:
      self._send({
          "jsonrpc": "2.0",
          "id": req_id,
          "error": {"code": -32601, "message": f"Unknown method: {method}"}
      })
  ```
- Remediation: Delete the unsolicited startup response; dispatch on `id is None` → notification (handle `notifications/initialized`, `cancelled` silently; never reply); add `ping` → `{}`; echo/validate `protocolVersion`; reject non-object top-level messages cleanly.
- Test idea: Drive `ManualMCPServer._handle_request` with `{"jsonrpc":"2.0","method":"notifications/initialized"}` (no `id`) and assert zero writes; assert `ping` returns a result; assert startup emits nothing until the first request.

### M5. Silent mock-data fallback in `scripts/kb_data_generator.py`: model failures produce hardcoded "facts" presented as extracted knowledge

- Location: `scripts/kb_data_generator.py:86-90` (model init failure → `self.model = None`), `:94-96` (no model → mock), `:127-129` (extraction exception → mock), summary printed at `:318-320`.
- Issue: If transformers/Outlines fail to load or extraction raises for any reason, `_generate_mock_facts` injects hardcoded Einstein/Socrates facts (pattern-matched on substrings of the input) and `main` prints "Generated N facts" with no indication the data is fabricated. Related softer case: `kb_openai_generator.py:68-70` returns `[]` on extraction error and reports "Generated 0 facts" without failing.
- Impact: Fail-open data integrity: hallucination-free-looking but fabricated content enters the KB pipeline and is loaded as real knowledge; operators get a success message. For a system whose whole point is grounded symbolic KBs, silently swapping in mock facts is dangerous.
- Evidence:
  ```python
  except Exception as e:
      print(f"Error during fact extraction: {e}")
      return self._generate_mock_facts(text, microtheory)
  ```
  ```python
  if not self.model:
      # Return mock data for demonstration
      return self._generate_mock_facts(text, microtheory)
  ```
- Remediation: Make mock mode opt-in (`--allow-mock`), otherwise exit nonzero on model failure; if mock is used, stamp the generated file with a `;;; MOCK DATA` banner and a loud warning.
- Test idea: Stub the model to raise; assert the script exits nonzero (default mode) and writes no output file, or writes a file whose first lines flag mock data.

---

## LOW

### L1. `query()` result-shape contract broken for scalar outputs; `_parse_atom` doesn't unescape string literals

- Location: `mcp/kb_mcp_server.py:157-173` (`results`/`count`/`grounded`), `:212-249` (`_parse_lisp_value`), `:251-272` (`_parse_atom`).
- Issue: When elisp prints a scalar (or an error string — see M3), `parsed` is a `str`; the response then has `"results": "<string>"`, `"count": len(string)` (character count), `"grounded": True`. Nested lists are returned as raw strings (no recursive parse), and quoted atoms keep their backslash escapes (`"a\"b"` → `a\"b`). The advertised shape ("results" as a list of facts) is not guaranteed.
- Impact: LLM consumers get type-unstable payloads (list vs string vs int) and wrong counts; escaped values are corrupted in round-trips. Correctness/interop, not security.
- Evidence:
  ```python
  "results": parsed if parsed else [],
  "count": len(parsed) if parsed else 0,
  "grounded": bool(parsed)
  ```
  ```python
  if atom.startswith('"') and atom.endswith('"'):
      return atom[1:-1]
  ```
- Remediation: Normalize: always return `results` as a list (wrap scalars), compute `count` only for list results, and unescape via `json.loads` on the quoted atom (which also fixes `\"`/`\\`).
- Test idea: Unit tests for `_parse_lisp_value`/`query` with inputs `'nil'`, `'"hello"'`, `'(a b)'`, `'((a b) (c d))'`, and an error string; assert result types and counts.

### L2. Unbounded reads/buffers: no stdin line cap, no output cap on captured Emacs stdout

- Location: `mcp/kb_mcp_server.py:297-303` (`input()` loop, no length limit), `:92` (`capture_output=True` buffers all stdout in memory).
- Issue: A client can send an arbitrarily long single line (memory exhaustion) — symbol inputs are capped at 100 chars but the *line* is not. Conversely, `kb_query` on a large KB (or an injected elisp loop printing endlessly, cf. H1) makes Emacs emit unbounded stdout that is fully buffered before the 30s timeout kills it.
- Impact: Local memory-exhaustion DoS against the MCP server process; bounded by the 30s timeout only loosely.
- Evidence:
  ```python
  while True:
      try:
          line = input()
  ```
  ```python
  result = subprocess.run(cmd, capture_output=True, text=True, timeout=30)
  ```
- Remediation: Cap request line length (read with a bounded reader, reject > ~1 MiB); stream/limit captured stdout (e.g. read with a size cap or `Popen` + incremental truncation).
- Test idea: Feed a 10 MiB line to the manual loop; assert rejection without OOM. (Requires refactor to be testable.)

### L3. Tool surface diverges between modes; `kb_init` is a no-op that lies

- Location: `mcp/kb_mcp_server.py:278-284` + `:381-388` + `:445-446` (manual: `kb_init` advertised, returns `{"status": "initialized"}` doing nothing), vs `:456-505` (SDK `list_tools` omits `kb_init` entirely).
- Issue: Which tools exist depends on `MCP_MANUAL`/SDK import success (`:531-544`), and the advertised `kb_init` performs no initialization (every `_run_elisp` already re-inits, cf. H2). A client that learned the manual toolset breaks under SDK mode, and vice versa.
- Impact: Interop/contract inconsistency; the LLM may call a tool whose "success" is fiction.
- Evidence:
  ```python
  def _handle_init(self, args: Dict) -> Dict:
      return {"status": "initialized"}
  ```
- Remediation: Share one tool-definition table between manual and SDK paths; either implement `kb_init` meaningfully (e.g. load persisted state — pairs with H2 fix) or remove it.
- Test idea: Assert `set(manual tool names) == set(SDK list_tools names)` in a test.

---

## NOTE

### N1. Test suite codifies a security posture the code doesn't have; key paths untested

- Location: `mcp/test_kb_mcp_server.py:98-113` (injection tests cover subject/predicate/object/microtheory but never `certainty` — the actual hole, H1), `:115-140` (global monkeypatch of `subprocess.run`, fragile under parallel runners though restored in `finally`), and no tests at all for `ManualMCPServer`, `_parse_lisp_value`/`_parse_atom`, or `assert_fact` success semantics (L1, M3, M4).
- Issue: The tests assert the *string-escaping* contract correctly (verified against `json.dumps` semantics), which likely created false assurance that "injection is prevented" — while the one unvalidated interpolation point sits directly below the tested code. Nothing pins the response-shape contracts the LLM depends on.
- Impact: Regressions in the untested paths ship silently; the security-relevant gap (H1) would not be caught by this suite.
- Evidence:
  ```python
  def test_query_rejects_injection_attempt(self):
      with self.assertRaises(ValueError):
          self.kb.query("foo)", "(evil-elisp)")
  ```
  (no analogous test for `assert_fact(..., certainty=...)`)
- Remediation: Add the certainty-injection tests (H1), returncode/error-envelope tests (M3), parser tests (L1), and a notification-handling test (M4); use `unittest.mock.patch("subprocess.run")` instead of global assignment.
- Test idea: See remediation items above; suite should fail against current `HEAD` for H1/M3 until fixed.
