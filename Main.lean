import Linter.Catalogue
import Linter.Verdict

open Linter

def usage : String := "usage: linter check --archive FILE.zip | linter check --diff FILE|- | linter check --archive FILE.zip --diff FILE|- | linter selftest"

def flagged (rule : Rule) (files : List SourceFile) : Nat :=
  ((Verdict.report [rule] ⟨.project (Intake.discover Catalogue.discovery files), .all⟩).findings.filter (·.rule == rule.id)).length

def sentence (text : String) : Bool := text.toList.head?.any Char.isUpper && !text.endsWith "."

def failures (rule : Rule) : List String :=
  (if sentence rule.why && sentence rule.fix then [] else [s!"{rule.id.word}: why and fix must be capitalised sentences without a final full stop"]) ++
  rule.checks.flatMap fun check => check.examples.flatMap fun sample =>
    (if flagged rule sample.bad == 0 then [s!"{rule.id.word}: bad example not flagged"] else []) ++
    (if flagged rule sample.good != 0 then [s!"{rule.id.word}: good example flagged"] else [])

def selftest : IO UInt32 := do
  let problems := Catalogue.rules.flatMap failures
  problems.forM IO.println
  IO.println s!"{Catalogue.rules.length} rules, {problems.length} failures"
  pure (if problems.isEmpty then 0 else 1)

def check (input : Intake.Input) : IO UInt32 := do
  match ← Intake.read Catalogue.discovery input with
  | .error problem =>
    IO.eprintln problem.message
    pure Outcome.incomplete.exitCode
  | .ok submission =>
    let report := Verdict.report Catalogue.rules submission
    IO.println (Verdict.toJson report).compress
    pure report.outcome.exitCode

def diffSource : String → Intake.DiffSource
  | "-" => .stdin
  | path => .file path

def main : List String → IO UInt32
  | ["check", "--archive", archive] => check (.archive archive)
  | ["check", "--diff", diff] => check (.diff (diffSource diff))
  | ["check", "--archive", archive, "--diff", diff] => check (.scoped archive (diffSource diff))
  | ["selftest"] => selftest
  | _ => do
    IO.eprintln usage
    pure 64
