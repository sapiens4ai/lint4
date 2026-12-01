# lint4

Token linter for Haskell, PureScript (with its JavaScript FFI) and Lean 4. It blocks
AI slop before it lands: partial functions, swallowed errors, empty defaults, stringly
types, hard-coded endpoints, stray clocks, comments. Code is never compiled.
Requires [elan](https://github.com/leanprover/elan), `zip`, `unzip` and `jq`.

```sh
lake build        # → .lake/build/bin/linter
```

## Use

`LINT4_URL` is the team service; ask the maintainers for it.

- CI: `uses: sapiens4ai/lint4/.github/workflows/check.yml@main` annotates a pull request.
- Push: install the hook (git 2.40+, `curl`, `jq`); it stops a push that is not `passed`.

```sh
curl -sSfL https://raw.githubusercontent.com/sapiens4ai/lint4/main/hooks/pre-push -o .git/hooks/pre-push && chmod +x .git/hooks/pre-push
```

| Endpoint | Body | Checks |
| --- | --- | --- |
| `/scoped` | JSON `{archive: base64 zip, diff}` | whole project, reports added lines |
| `/diff` | `git diff --unified=100000` | changed files only |
| `/full` | zip of the source | everything |

The report lists findings (`no-go`, `warning`, `could-be-better`), each with `why` and
`fix`, files left `skipped` with a reason, and an `outcome`: `blocked` on any no-go,
`incomplete` when a file could not be checked, else `passed`.

## Rules

- The same rules for every project: no config, baselines or suppressions.
- One clock per runtime. A second time primitive blocks every one; the rest waits for
  events or pulse ticks.
- No comments in code: names and types carry the meaning.
- Diff and scoped checks report added lines only, so legacy code stays quiet.
- Generated, vendored and minified files are skipped and listed; changing one makes
  the check `incomplete`.
- The hook and CI fail closed: no report means no push.
- Tokens carry no scope: a timer hidden in a helper counts once, and JavaScript
  `.catch(() => {})` is not checked.

Exit codes: `0` passed, `1` blocked, `2` incomplete or rejected input.

## Develop

A rule is one value in `Linter/Catalogue/<Category>.lean` with `why`, `fix`, a pattern
and bad and good examples; `selftest` runs every example through the real pipeline.

```sh
.lake/build/bin/linter check --archive src.zip --diff change.diff
.lake/build/bin/linter selftest && tests/run.sh
```

Deploy: `sam build --template service/template.yaml && sam deploy --guided`.
