# lint4

Team linter for Haskell, PureScript (with its JavaScript FFI) and Lean 4. It
blocks AI slop and bad practice before it lands: partial functions, swallowed
errors, empty defaults, stringly types, hard-coded endpoints, stray clocks,
comments. Every finding carries `why` and `fix`, so a person or a coding agent
can repair the code without asking. Rules are the same for any code: no config,
baselines or suppressions.

## Use

`LINT4_URL` is the team endpoint; ask the maintainers for it.

| Job | Request |
| --- | --- |
| Check my change in its project | `POST $LINT4_URL/scoped`, body = JSON `{"archive": base64 zip of the source, "diff": git diff --unified=100000}` |
| Check my change alone | `POST $LINT4_URL/diff`, body = `git diff --unified=100000` |
| Check the whole project | `POST $LINT4_URL/full`, body = a zip of the source |

```sh
jq -n --rawfile archive <(git archive --format=zip HEAD | base64) --rawfile diff <(git diff --no-color --unified=100000 main...HEAD) \
  '{archive: $archive, diff: $diff}' | curl -sS --compressed --data-binary @- "$LINT4_URL/scoped"
git diff --no-color --unified=100000 main...HEAD | curl -sS --compressed --data-binary @- "$LINT4_URL/diff"
git archive --format=zip HEAD > src.zip && curl -sS --compressed --data-binary @src.zip "$LINT4_URL/full"
```

The answer is one JSON report: findings rated `no-go`, `warning` or
`could-be-better`, and an `outcome` of `blocked` (any no-go), `incomplete` (a
file could not be checked) or `passed`. Diff and scoped modes report only
findings that touch added lines, and errors and skips only for changed files, so
legacy code stays quiet. Scoped mode runs every rule over the whole archive, and
every changed source file must be in it as the diff's new side. Diff mode sees
only the changed files: rules that compare modules do not run there, and every
time primitive on an added line is a no-go. `skipped` lists each file or root
directory left unchecked with its `reason`: `generated` (the leading comments
say generated and do not edit), `vendored` (`node_modules`, `output` or another
tool directory at the project root) or `minified` (a one-line JavaScript bundle
without a `.purs` module). A changed skipped file makes a diff or scoped check
`incomplete`. Bad input gets HTTP 400 with the reason. A request body is limited
to 6 MB, the Lambda Function URL limit.

To see findings on every `git push` and stop a push that is not `passed`,
install the hook in a repository; it sends the commit's `.hs`, `.purs`, `.lean`
and `.js` files with the diff to `/scoped`, or the diff alone to `/diff` when
that request would exceed the limit, and stops the push when no report comes
back (needs `curl`, `jq` and `base64`):

```sh
curl -sSfL https://raw.githubusercontent.com/sapiens4ai/lint4/main/hooks/pre-push -o .git/hooks/pre-push && chmod +x .git/hooks/pre-push
```

## How it works

`Intake` unpacks the zip or rebuilds changed files from the diff and keeps
`.hs`, `.purs`, `.lean` and `.js`; a `.js` file without a `.purs` module of the
same name is checked and reported as an orphan FFI module. A hand-written lexer
per language turns each file into tokens, so a word inside a string or comment
never matches code. `Match` runs the token patterns and metrics of every rule in
`Linter/Catalogue/`, and `Verdict` builds the report. Submitted code is never
compiled: it often cannot be built, and one token engine covers all four
languages.

A rule is one value in `Linter/Catalogue/<Category>.lean` with an id, `why`,
`fix`, a pattern and at least one bad and one good example. A rule without
examples does not compile, and `selftest` checks every example through the real
pipeline.

Team policy: no comments in code and one clock per submitted archive. Each
runtime (Haskell; PureScript with its FFI JavaScript; Lean) may call a time
primitive of `safety/timer` at one place, the pulse; other code waits for an
event or for pulse ticks. A second call makes every call in that runtime a
no-go, and each finding lists the others under `related`.

Tokens carry no scope, so some cases pass: a time primitive inside a helper
counts once however often the helper is called; an unqualified `lookup`
imported from `Data.Aeson.KeyMap` reads as Prelude's; a negated search of
serialized JSON such as `!j.compress.contains "error"` is not flagged; and
`_ <-` after an explicit `{` or `;` in a `do` block is not taken as a statement.

## Develop

Requires [elan](https://github.com/leanprover/elan), `unzip`, `zip` and `jq`.

```sh
lake build
.lake/build/bin/linter check --diff change.diff
.lake/build/bin/linter check --archive src.zip --diff change.diff
.lake/build/bin/linter selftest
tests/run.sh
```

Exit code: 0 passed, 1 blocked, 2 incomplete or rejected input.

## CI and deploy

Other repositories call `uses: sapiens4ai/lint4/.github/workflows/check.yml@main`:
it sends the source files of `HEAD` with the pull request or push diff to
`/scoped`, falling back to `/diff` like the hook, annotates findings in the code
and fails when no report comes back.

`service/` holds the AWS Lambda image and SAM template; deploy with
`sam build --template service/template.yaml && sam deploy --guided`.
