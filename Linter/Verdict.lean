import Lean.Data.Json
import Linter.Match

namespace Linter.Verdict

open Lean Linter

def findingsIn (coverage : Coverage) (files : List CheckedFile) (rule : Rule) : List Finding :=
  rule.checks.flatMap fun check =>
    (Match.detectorHits coverage check.detector files).map fun placed =>
      { rule := rule.id, severity := placed.severity, path := placed.path, line := placed.hit.start.line,
        column := placed.hit.start.column, span := placed.hit.span, snippet := placed.hit.snippet.replace "\r" "",
        related := placed.hit.related, why := rule.why, fix := rule.fix }

def before (a b : Finding) : Bool :=
  if a.path != b.path then a.path < b.path
  else if a.line != b.line then a.line < b.line
  else if a.column != b.column then a.column < b.column
  else a.rule.word < b.rule.word

def outcome (findings : List Finding) (errors : List FileError) (unchecked : List Skipped) : Outcome :=
  if findings.any (·.severity == .noGo) then .blocked
  else if errors.isEmpty && unchecked.isEmpty then .passed
  else .incomplete

def touches (added : List AddedLines) (finding : Finding) : Bool :=
  added.any fun entry =>
    entry.path == finding.path && entry.lines.any fun line => finding.span.first ≤ line && line ≤ finding.span.last

def touchesPath (added : List AddedLines) (path : String) : Bool :=
  added.any fun entry => entry.path == path || entry.path.startsWith (path ++ "/")

def kept : Focus → Finding → Bool
  | .all, _ => true
  | .added lines, finding => touches lines finding

def shown : Focus → String → Bool
  | .all, _ => true
  | .added lines, path => touchesPath lines path

def checkedFile : Discovered → List CheckedFile
  | .checked file | .orphan file => [file]
  | .unreadable _ _ | .skipped _ => []

def unreadable : Discovered → List FileError
  | .unreadable _ problem => [problem]
  | .checked _ | .orphan _ | .skipped _ => []

def counted : Discovered → List Language
  | .checked file | .orphan file => [file.language]
  | .unreadable language _ => [language]
  | .skipped _ => []

def skippedFile : Discovered → List Skipped
  | .skipped file => [file]
  | .checked _ | .unreadable _ _ | .orphan _ => []

def unchecked : Focus → List Skipped → List Skipped
  | .all, _ => []
  | .added _, skipped => skipped

def report (rules : List Rule) (submission : Submission) : Report :=
  let found := submission.coverage.codebase.found
  let files := found.flatMap checkedFile
  let findings := ((rules.flatMap (findingsIn submission.coverage files)).filter (kept submission.focus)).toArray.qsort before |>.toList
  let errors := (((found.flatMap unreadable).filter (shown submission.focus ·.path)).toArray.qsort fun a b => a.path < b.path).toList
  let languages := found.flatMap counted
  let checked := Language.all.map fun language => (language, (languages.filter (· == language)).length)
  let skipped := (((found.flatMap skippedFile).filter (shown submission.focus ·.path)).toArray.qsort fun a b => a.path < b.path).toList
  { mode := submission.mode, outcome := outcome findings errors (unchecked submission.focus skipped), checked, findings, errors, skipped }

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
    ("mode", Lean.toJson report.mode), ("outcome", Lean.toJson report.outcome.word),
    ("checked", Json.mkObj (report.checked.map fun (language, count) => (language.word, Lean.toJson count))),
    ("findings", Json.arr (report.findings.map findingJson).toArray),
    ("errors", Json.arr (report.errors.map fun problem =>
      Json.mkObj [("path", Lean.toJson problem.path), ("message", Lean.toJson problem.message)]).toArray),
    ("skipped", Json.arr (report.skipped.map fun file =>
      Json.mkObj [("path", Lean.toJson file.path), ("reason", Lean.toJson file.reason.word)]).toArray)]

end Linter.Verdict
