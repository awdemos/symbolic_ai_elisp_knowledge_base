"""Tests for the KB MCP server Elisp escaping/validation layer."""

import json
import sys
import unittest
from pathlib import Path

# Ensure the mcp package is importable when running tests directly.
SCRIPT_DIR = Path(__file__).resolve().parent
sys.path.insert(0, str(SCRIPT_DIR))

from kb_mcp_server import KBEmacsInterface  # noqa: E402


class TestElispString(unittest.TestCase):
    def test_simple_string(self):
        self.assertEqual(KBEmacsInterface._elisp_string("hello"), '"hello"')

    def test_escapes_quotes(self):
        self.assertEqual(
            KBEmacsInterface._elisp_string('say "hi"'),
            '"say \\"hi\\""',
        )

    def test_escapes_backslash(self):
        self.assertEqual(
            KBEmacsInterface._elisp_string("a\\b"),
            '"a\\\\b"',
        )

    def test_escapes_newline(self):
        self.assertEqual(
            KBEmacsInterface._elisp_string("a\nb"),
            '"a\\nb"',
        )


class TestValidateSymbol(unittest.TestCase):
    def test_accepts_simple_symbol(self):
        self.assertEqual(KBEmacsInterface._validate_symbol("Socrates", "subject"), "Socrates")

    def test_accepts_dashes_and_underscores(self):
        self.assertEqual(
            KBEmacsInterface._validate_symbol("foo-bar_baz", "predicate"),
            "foo-bar_baz",
        )

    def test_rejects_injection_chars(self):
        for bad in ["foo)bar", "foo'bar", "foo(bar", "a;b", "foo\"bar", "a b"]:
            with self.subTest(value=bad):
                with self.assertRaises(ValueError):
                    KBEmacsInterface._validate_symbol(bad, "subject")

    def test_rejects_long_value(self):
        with self.assertRaises(ValueError):
            KBEmacsInterface._validate_symbol("x" * 101, "subject")

    def test_allows_none(self):
        self.assertIsNone(KBEmacsInterface._validate_symbol(None, "microtheory"))


class TestBuildElisp(unittest.TestCase):
    def setUp(self):
        self.kb = KBEmacsInterface(lisp_dir=str(SCRIPT_DIR / ".." / "lisp"))

    def test_query_elisp_no_microtheory(self):
        elisp = self.kb._build_query_elisp("Socrates", "is-a")
        self.assertIn('(intern "Socrates")', elisp)
        self.assertIn('(intern "is-a")', elisp)
        self.assertIn("kb-mt nil", elisp)
        self.assertNotIn("'Socrates", elisp)

    def test_query_elisp_with_microtheory(self):
        elisp = self.kb._build_query_elisp("Socrates", "is-a", "CommonSenseMt")
        self.assertIn('(intern "CommonSenseMt")', elisp)

    def test_query_elisp_escapes_quotes(self):
        # Validation rejects strings with injection characters, but the escaping
        # layer itself must be robust for paths and other string inputs.
        escaped = KBEmacsInterface._elisp_string('foo"bar')
        self.assertEqual(escaped, '"foo\\"bar"')

    def test_assert_elisp_structure(self):
        elisp = self.kb._build_assert_elisp("Socrates", "is-a", "human", 0.95, "BaseMt")
        self.assertIn('(intern "Socrates")', elisp)
        self.assertIn('(intern "human")', elisp)
        self.assertIn("0.95", elisp)
        self.assertIn('(intern "BaseMt")', elisp)

    def test_reason_elisp_no_microtheory(self):
        self.assertEqual(self.kb._build_reason_elisp(), "(prin1 (kb-reason nil))")

    def test_reason_elisp_with_microtheory(self):
        elisp = self.kb._build_reason_elisp("CommonSenseMt")
        self.assertEqual(elisp, '(prin1 (kb-reason (intern "CommonSenseMt")))')


class TestInjectionRejected(unittest.TestCase):
    def setUp(self):
        self.kb = KBEmacsInterface(lisp_dir=str(SCRIPT_DIR / ".." / "lisp"))

    def test_query_rejects_injection_attempt(self):
        with self.assertRaises(ValueError):
            self.kb.query("foo)", "(evil-elisp)")

    def test_assert_rejects_injection_attempt(self):
        with self.assertRaises(ValueError):
            self.kb.assert_fact("foo'", "bar", "baz)\n(message \"pwned\")")

    def test_reason_rejects_injection_attempt(self):
        with self.assertRaises(ValueError):
            self.kb.reason("CommonSenseMt)\n(kb-clear)")

    def test_assert_rejects_certainty_injection(self):
        # certainty is interpolated raw into elisp source; it must be a number.
        for bad in ['0.9) (message "pwned") ((prin1', "0.9", True, None, [0.9], 1.5, -0.1, float("nan"), float("inf")]:
            with self.subTest(value=repr(bad)):
                with self.assertRaises(ValueError):
                    self.kb.assert_fact("a", "b", "c", certainty=bad)

    def test_assert_accepts_valid_certainty(self):
        for good in [0.9, 1, 0, 0.0, 1.0]:
            with self.subTest(value=repr(good)):
                # Validation must not raise; do not run emacs here.
                self.assertEqual(KBEmacsInterface._validate_certainty(good), float(good))


class TestRunElispCommand(unittest.TestCase):
    def test_load_path_is_escaped(self):
        escaped_dir = KBEmacsInterface._elisp_string('/tmp/kb"lisp')
        self.assertEqual(escaped_dir, json.dumps('/tmp/kb"lisp', ensure_ascii=True))

    def test_run_elisp_load_path_argument(self):
        kb = KBEmacsInterface(lisp_dir=str(SCRIPT_DIR / ".." / "lisp"))
        captured = {}

        def fake_run(cmd, **_kwargs):
            captured["cmd"] = cmd
            class _Result:
                stdout = ""
                stderr = ""
            return _Result()

        original_run = __import__("subprocess").run
        try:
            __import__("subprocess").run = fake_run
            kb._run_elisp("(prin1 t)")
        finally:
            __import__("subprocess").run = original_run

        load_path_eval = captured["cmd"][3]
        self.assertIn('"', load_path_eval, load_path_eval)
        self.assertTrue(load_path_eval.startswith("(add-to-list 'load-path "))


if __name__ == "__main__":
    unittest.main()
