import Linter.Domain
import Linter.Lexer
import Linter.Intake.Diff
import Linter.Intake.Archive

namespace Linter.Intake

open Linter System

structure Foreign where
  script : String
  host : String
  page : String
  language : Language

inductive Marker where
  | header (phrases : List (List String))
  | minified (maxLines : Nat) (longest : Nat)

def Marker.reason : Marker → Skip
  | .header _ => .generated
  | .minified _ _ => .minified

structure Policy where
  vendored : List String
  foreign : Foreign
  generated : List Marker
  limits : Limits

inductive DiffSource where
  | stdin
  | file (path : FilePath)

inductive Input where
  | archive (path : FilePath)
  | diff (source : DiffSource)
  | scoped (archive : FilePath) (diff : DiffSource)

inductive IntakeError where
  | unpack (archive : FilePath) (detail : String)
  | unreadable (source : String) (detail : String)
  | malformed (detail : String)
  | empty
  | coloured
  | unchanged
  | oversized (excess : Excess)
  | escaping (entry : String)
  | nothing

def IntakeError.message : IntakeError → String
  | .unpack archive detail => s!"cannot unpack {archive}: {detail}"
  | .unreadable source detail => s!"cannot read {source}: {detail}"
  | .malformed detail => detail
  | .empty => "the diff is empty: nothing to check"
  | .coloured => "the diff contains terminal colour codes: produce it with git diff --no-color --unified=100000"
  | .unchanged => "no changed file found: send a unified diff with hunks, produced by git diff --no-color --unified=100000"
  | .oversized excess => excess.message
  | .escaping entry => s!"archive entry {entry} points outside the archive"
  | .nothing => "nothing to check: the archive has no .hs, .purs, .lean or FFI .js files"

inductive Kind where
  | source (language : Language)
  | orphan

def relative (root path : FilePath) : String :=
  (path.toString.drop (root.toString.length + 1)).toString

def sibling (path extension : String) : String := ((System.FilePath.mk path).withExtension extension).toString

def kindOf (foreign : Foreign) (hosted : String → Bool) (loaded : String → Bool) (path : String) : Option Kind :=
  match (System.FilePath.mk path).extension with
  | some extension =>
    if extension != foreign.script then (Language.ofExtension extension).map .source
    else if hosted (sibling path foreign.host) then some (.source foreign.language)
    else if loaded path then none
    else some .orphan
  | none => none

def lowered (text : String) : String := String.ofList (text.toList.map Char.toLower)

def attributeValue (value : String) : String :=
  match value.toList with
  | quote :: rest => if quote == '"' || quote == '\'' then String.ofList (rest.takeWhile (· != quote)) else value
  | [] => value

def scriptSource (setting : String) : Option String :=
  if (lowered setting).startsWith "src=" then some (attributeValue (String.ofList (setting.toList.drop 4))) else none

def scriptSources (html : String) : List String :=
  (html.splitOn "<").drop 1 |>.flatMap fun piece =>
    let tag := piece.toList.takeWhile (· != '>') |>.map fun c => if c.isWhitespace then ' ' else c
    match (String.ofList tag).splitOn " " with
    | name :: attributes => if lowered name == "script" then attributes.filterMap scriptSource else []
    | [] => []

def servedPath (address : String) : Option String :=
  let path := ((address.splitOn "?").headD "").splitOn "#" |>.headD ""
  let segments := (path.splitOn "/").filter fun segment => !segment.isEmpty && segment != "." && segment != ".."
  if (address.splitOn "//").length > 1 || segments.isEmpty then none else some ("/".intercalate segments)

def pageScripts (foreign : Foreign) (pages : List SourceFile) : List String :=
  pages.flatMap fun page =>
    if (System.FilePath.mk page.path).extension == some foreign.page then (scriptSources page.code).filterMap servedPath else []

def loadedBy (scripts : List String) (path : String) : Bool :=
  scripts.any fun script => path == script || path.endsWith ("/" ++ script)

def kindLanguage : Kind → Language
  | .source language => language
  | .orphan => .javascript

def marks (kind : Kind) (code : String) : Marker → Bool
  | .header phrases =>
    (lexFile (kindLanguage kind) code).toOption.any fun tokens =>
      let head := String.join ((tokens.takeWhile (·.kind == .comment)).toList.map (·.text))
      phrases.all fun options => options.any fun phrase => (head.splitOn phrase).length > 1
  | .minified maxLines longest =>
    let lines := (code.trimAsciiEnd.toString.splitOn "\n")
    kind matches .orphan && lines.length ≤ maxLines && lines.any (·.length ≥ longest)

def place (policy : Policy) (kind : Kind) (source : SourceFile) : Discovered :=
  match policy.generated.find? (marks kind source.code), kind with
  | some marker, _ => .skipped ⟨source.path, marker.reason⟩
  | none, .source language => .checked ⟨language, source⟩
  | none, .orphan => .orphan source.path

def pairedHosts (foreign : Foreign) (paths : List String) : List String :=
  paths.filter fun path =>
    (System.FilePath.mk path).extension == some foreign.host && paths.contains (sibling path foreign.script)

def discover (policy : Policy) (files : List SourceFile) : Codebase :=
  let paths := files.map (·.path)
  let loaded := loadedBy (pageScripts policy.foreign files)
  ⟨files.filterMap fun file => (kindOf policy.foreign paths.contains loaded file.path).map (place policy · file), pairedHosts policy.foreign paths⟩

def decoded (bytes : ByteArray) : Except String String :=
  match String.fromUTF8? bytes with
  | some text => .ok text
  | none => .error "file is not valid UTF-8 text"

def readSource (root path : FilePath) : IO (Except String String) := do
  match ← (IO.FS.readBinFile path).toBaseIO with
  | .ok bytes => pure (decoded bytes)
  | .error problem => pure (.error ((toString problem).replace (root.toString ++ "/") ""))

def found (policy : Policy) (root : FilePath) (names : List String) (loaded : String → Bool) (path : FilePath) :
    IO (List Discovered) := do
  let name := relative root path
  match kindOf policy.foreign names.contains loaded name with
  | none => pure []
  | some kind =>
    match ← readSource root path, kind with
    | .ok code, _ => pure [place policy kind ⟨name, code⟩]
    | .error message, .source language => pure [.unreadable language ⟨name, message⟩]
    | .error _, .orphan => pure [.orphan name]

def pagesIn (foreign : Foreign) (root : FilePath) (paths : List FilePath) : IO (List SourceFile) :=
  (paths.filter (·.extension == some foreign.page)).filterMapM fun path => do
    pure ((← readSource root path).toOption.map (SourceFile.mk (relative root path)))

def vendoredPath (policy : Policy) (path : String) : Bool :=
  (System.FilePath.mk path).components.head?.any policy.vendored.contains

def collect (policy : Policy) (root : FilePath) : IO Codebase := do
  let paths ← root.walkDir fun dir => do
    let link := (← dir.symlinkMetadata).type == .symlink
    pure (!link && !vendoredPath policy (relative root dir))
  let mut plain : List FilePath := []
  for path in paths do
    if (← path.symlinkMetadata).type != .symlink then plain := path :: plain
  let names := plain.reverse.map (relative root ·)
  let vendored := (names.filter (vendoredPath policy)).map fun name => Discovered.skipped ⟨name, .vendored⟩
  let loaded := loadedBy (pageScripts policy.foreign (← pagesIn policy.foreign root plain))
  let discovered ← plain.reverse.flatMapM (found policy root names loaded)
  pure ⟨vendored ++ discovered, pairedHosts policy.foreign names⟩

def changesIn (text : String) : Except IntakeError (List Changed) := do
  if text.trimAscii.isEmpty then throw .empty
  let changes ← (parse text).mapError .malformed
  if changes.any (·.hunks > 0) then pure changes
  else if (text.splitOn "\x1b[").length > 1 then throw .coloured
  else throw .unchanged

def edited (changes : List Changed) : List (String × Changed) :=
  changes.filterMap fun changed => changed.path.bind fun path => if changed.hunks == 0 then none else some (path, changed)

def addedLines (changes : List Changed) : List AddedLines :=
  (edited changes).map fun (path, changed) => ⟨path, changed.added.toList⟩

def rebuild (policy : Policy) (changes : List Changed) : Submission :=
  let sources := (edited changes).map fun (path, changed) => SourceFile.mk path (String.join (changed.lines.toList.map (· ++ "\n")))
  let found := sources.filterMap fun source =>
    (kindOf policy.foreign (fun _ => true) (fun _ => false) source.path).map fun kind =>
      if vendoredPath policy source.path then .skipped ⟨source.path, .vendored⟩ else place policy kind source
  .diff found (addedLines changes)

def diffText : DiffSource → IO String
  | .stdin => do (← IO.getStdin).readToEnd
  | .file path => IO.FS.readFile path

def sourceName : DiffSource → String
  | .stdin => "standard input"
  | .file path => path.toString

def admitted (limits : Limits) (found : List Entry) : Except IntakeError Unit :=
  match found, found.find? escapes, excess limits found with
  | [], _, _ => .error .nothing
  | _, some entry, _ => .error (.escaping entry.name)
  | _, none, some problem => .error (.oversized problem)
  | _ :: _, none, none => .ok ()

def isChecked : Discovered → Bool
  | .checked _ | .unreadable _ _ => true
  | .orphan _ | .skipped _ => false

def measured (root : FilePath) : Nat → List FilePath → List Entry → IO (List Entry)
  | 0, _, found => pure found
  | _ + 1, [], found => pure found
  | fuel + 1, path :: pending, found => do
    let metadata ← path.symlinkMetadata
    let listed (size : Nat) := if path == root then found else ⟨relative root path, size⟩ :: found
    match metadata.type with
    | .dir => measured root fuel ((← path.readDir).toList.map (·.path) ++ pending) (listed 0)
    | .file | .symlink | .other => measured root fuel pending (listed metadata.byteSize.toNat)

def extracted (policy : Policy) (archive dir : FilePath) : IO (Except IntakeError Codebase) := do
  let out ← IO.Process.output { cmd := "unzip", args := #["-qq", archive.toString, "-d", dir.toString] }
  let root ← IO.FS.realPath dir
  if let some problem := excess policy.limits ((← measured root (policy.limits.entries + 2) [root] []).reverse) then
    return .error (.oversized problem)
  if out.exitCode != 0 then return .error (.unpack archive out.stderr.trimAscii.toString)
  let codebase ← collect policy root
  return if codebase.found.any isChecked then .ok codebase else .error .nothing

def unpacked (policy : Policy) (archive : FilePath) : IO (Except IntakeError Codebase) := do
  let listing ← IO.Process.output { cmd := "unzip", args := #["-Z", "-s", archive.toString] }
  if listing.exitCode > 1 then return .error (.unpack archive (listing.stderr ++ listing.stdout).trimAscii.toString)
  match admitted policy.limits (entries listing.stdout) with
  | .error problem => pure (.error problem)
  | .ok () => IO.FS.withTempDir (extracted policy archive)

def project (policy : Policy) (archive : FilePath) : ExceptT IntakeError IO Codebase := ExceptT.mk do
  match ← (unpacked policy archive).toBaseIO with
  | .ok result => pure result
  | .error problem => pure (.error (.unpack archive (toString problem)))

def changesOf (source : DiffSource) : ExceptT IntakeError IO (List Changed) := ExceptT.mk do
  match ← (diffText source).toBaseIO with
  | .ok text => pure (changesIn text)
  | .error problem => pure (.error (.unreadable (sourceName source) (toString problem)))

def read (policy : Policy) : Input → IO (Except IntakeError Submission)
  | .archive archive => (Submission.full <$> project policy archive).run
  | .diff source => (rebuild policy <$> changesOf source).run
  | .scoped archive source => (Submission.scoped <$> project policy archive <*> (addedLines <$> changesOf source)).run

end Linter.Intake
