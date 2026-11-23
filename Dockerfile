FROM alpine:3.23 AS builder

RUN apk add --no-cache emacs-nox make

WORKDIR /app
COPY lisp/ ./lisp/
COPY test/ ./test/
COPY Makefile README.md LICENSE ./
COPY docs/ ./docs/

# Do not trust bytecode from the build context or an earlier stage.
RUN find lisp -type f -name '*.elc' -delete

# The legacy kb-system.el is not loaded by the main API and has a pre-existing
# parse error. Compile the active modules, then run the complete ERT runner.
RUN make test LISP_FILES="$(find lisp -maxdepth 1 -type f -name '*.el' ! -name 'kb-system.el' -print)"

FROM alpine:3.23

RUN apk add --no-cache emacs-nox \
    && addgroup -g 1001 kbuser \
    && adduser -D -u 1001 -G kbuser kbuser

WORKDIR /app
COPY --from=builder --chown=kbuser:kbuser /app/lisp/ ./lisp/
COPY --from=builder --chown=kbuser:kbuser /app/test/ ./test/
COPY --from=builder --chown=kbuser:kbuser /app/docs/ ./docs/
COPY --from=builder --chown=kbuser:kbuser /app/Makefile /app/README.md /app/LICENSE ./

RUN mkdir -p /app/data && chown kbuser:kbuser /app/data

USER kbuser

CMD ["emacs", "-Q", "--batch", "-L", "/app/lisp", "--eval", "(progn (require 'kb-advanced-system) (kb-init) (kb-assert 'container 'status 'ready) (message \"Query result: %S\" (kb-query 'container 'status)) (kb-status))"]

LABEL org.opencontainers.image.title="Symbolic AI Knowledge Base"
LABEL org.opencontainers.image.version="2.1"
LABEL org.opencontainers.image.description="Symbolic AI knowledge base with microtheories and persistence"
LABEL org.opencontainers.image.source="https://github.com/awdemos/symbolic_ai_elisp_knowledge_base"
