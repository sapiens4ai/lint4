import Lean.Data.Json
import Linter.Match

namespace Linter.Verdict

open Lean Linter

def findingsIn (submission : Submission) (files : List CheckedFile) (rule : Rule) : List Finding :=
  rule.checks.flatMap fun check =>
    (Match.detectorHits submission check.detector files).map fun placed =>
      { rule := rule.id, severity := placed.severity, path := placed.path, line := placed.hit.start.line,
        column := placed.hit.start.column, span := placed.hit.span, snippet := placed.hit.snippet.replace "\r" "",
        related := placed.hit.related, why := rule.why, fix := rule.fix }

def before (a b : Finding) : Bool :=
  let (here, there) := ((a.path, ⟨a.line, a.column⟩), (b.path, ⟨b.line, b.column⟩))
  Match.earlier here there || (here == there && a.rule.word < b.rule.word)

def outcome (findings : List Finding) (errors : List FileError) (unchecked : List Skipped) : Outcome :=
  if findings.any (·.severity == .noGo) then .blocked
  else if errors.isEmpty && unchecked.isEmpty then .passed
  else .incomplete

def covers (span : Span) : Added → Bool
  | .only lines => lines.any fun line => span.first ≤ line && line ≤ span.last
  | .every => true

def touches (added : List AddedLines) (finding : Finding) : Bool :=
  added.any fun entry => entry.path == finding.path && covers finding.span entry.added

def touchesPath (added : List AddedLines) (path : String) : Bool :=
  added.any fun entry => entry.path == path || entry.path.startsWith (path ++ "/")

def checkedFile : Discovered → List CheckedFile
  | .checked file => [file]
  | .unreadable _ _ | .skipped _ => []

def unreadable : Discovered → List FileError
  | .unreadable _ problem => [problem]
  | .checked _ | .skipped _ => []

def counted : Discovered → List Language
  | .checked file => [file.language]
  | .unreadable language _ => [language]
  | .skipped _ => []

def skippedFile : Discovered → List Skipped
  | .skipped file => [file]
  | .checked _ | .unreadable _ _ => []

def byPath (path : α → String) (items : List α) : List α :=
  (items.toArray.qsort fun a b => path a < path b).toList

def report (rules : List Rule) (submission : Submission) : Report :=
  let found := submission.codebase.found
  let all := (rules.flatMap (findingsIn submission (found.flatMap checkedFile))).toArray.qsort before |>.toList
  let problems := byPath (·.path) (found.flatMap unreadable)
  let unchecked := byPath (·.path) (found.flatMap skippedFile)
  let (findings, errors, skipped, changedSkips) := match submission.focus with
    | .all => (all, problems, unchecked, [])
    | .added lines =>
      let changed := unchecked.filter (touchesPath lines ·.path)
      (all.filter (touches lines), problems.filter (touchesPath lines ·.path), changed, changed)
  let languages := found.flatMap counted
  let checked := Language.all.map fun language => (language, (languages.filter (· == language)).length)
  { mode := submission.mode, outcome := outcome findings errors changedSkips, checked, findings, errors, skipped }

def relatedJson : List Site → List (String × Json)
  | [] => []
  | sites => [("related", Json.arr (sites.map fun site => Json.mkObj [("path", toJson site.path), ("line", toJson site.line)]).toArray)]

def findingJson (finding : Finding) : Json :=
  Json.mkObj ([
    ("rule", toJson finding.rule.word), ("severity", toJson finding.severity.word),
    ("path", toJson finding.path), ("line", toJson finding.line), ("column", toJson finding.column),
    ("span", Json.mkObj [("first", toJson finding.span.first), ("last", toJson finding.span.last)]),
    ("snippet", toJson finding.snippet)] ++ relatedJson finding.related ++ [("why", toJson finding.why), ("fix", toJson finding.fix)])

def toJson (report : Report) : Json :=
  Json.mkObj [
    ("mode", Lean.toJson report.mode.word), ("outcome", Lean.toJson report.outcome.word),
    ("checked", Json.mkObj (report.checked.map fun (language, count) => (language.word, Lean.toJson count))),
    ("findings", Json.arr (report.findings.map findingJson).toArray),
    ("errors", Json.arr (report.errors.map fun problem =>
      Json.mkObj [("path", Lean.toJson problem.path), ("message", Lean.toJson problem.message)]).toArray),
    ("skipped", Json.arr (report.skipped.map fun file =>
      Json.mkObj [("path", Lean.toJson file.path), ("reason", Lean.toJson file.reason.word)]).toArray)]

end Linter.Verdict
