import Linter.Domain
import Linter.Lexer
import Linter.Intake.Diff
import Linter.Intake.Archive

namespace Linter.Intake

open Linter System

structure Foreign where
  script : String
  host : String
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
  | missing (path : String)
  | differs (path : String)

def IntakeError.message : IntakeError → String
  | .unpack archive detail => s!"cannot unpack {archive}: {detail}"
  | .unreadable source detail => s!"cannot read {source}: {detail}"
  | .malformed detail => detail
  | .empty => "the diff is empty: nothing to check"
  | .coloured => "the diff contains terminal colour codes: produce it with git diff --no-color --unified=100000"
  | .unchanged => "no changed file found: send a unified diff produced by git diff --no-color --text --unified=100000"
  | .oversized excess => excess.message
  | .escaping entry => s!"archive entry {entry} points outside the archive"
  | .nothing => "nothing to check: the archive has no .hs, .purs, .lean or .js files"
  | .missing path => s!"the diff changes {path} but the archive does not contain it: send the archive and the diff of one commit"
  | .differs path => s!"{path} in the archive differs from the diff: send the archive and the diff of one commit"

def relative (root path : FilePath) : String :=
  (path.toString.drop (root.toString.length + 1)).toString

def sibling (path extension : String) : String := ((System.FilePath.mk path).withExtension extension).toString

def languageOf (foreign : Foreign) (path : String) : Option Language :=
  (System.FilePath.mk path).extension.bind fun extension =>
    if extension == foreign.script then some foreign.language else Language.ofExtension extension

def withExtension (extension : String) (path : String) : Bool := (System.FilePath.mk path).extension == some extension

def orphans (foreign : Foreign) (paths : List String) : List String :=
  paths.filter fun path => withExtension foreign.script path && !paths.contains (sibling path foreign.host)

def pairedHosts (foreign : Foreign) (paths : List String) : List String :=
  paths.filter fun path => withExtension foreign.host path && paths.contains (sibling path foreign.script)

def marks (strays : List String) (source : SourceFile) (lexed : Except LexError (Array Token)) : Marker → Bool
  | .header phrases =>
    lexed.toOption.any fun tokens =>
      let head := String.join ((tokens.toList.takeWhile (·.kind matches .comment | .pragma)).filter (·.kind == .comment) |>.map (·.text))
      phrases.all fun options => options.any fun phrase => (head.splitOn phrase).length > 1
  | .minified maxLines longest =>
    let lines := (source.code.trimAsciiEnd.toString.splitOn "\n")
    strays.contains source.path && lines.length ≤ maxLines && lines.any (·.length ≥ longest)

def lexError (path : String) (problem : LexError) : FileError :=
  ⟨path, s!"{problem.position.line}:{problem.position.column}: {problem.message}"⟩

def place (policy : Policy) (strays : List String) (language : Language) (source : SourceFile) : Discovered :=
  let lexed := lexFile language source.code
  match policy.generated.find? (marks strays source lexed), lexed with
  | some marker, _ => .skipped ⟨source.path, marker.reason⟩
  | none, .ok tokens => .checked ⟨language, source, tokens.toList⟩
  | none, .error problem => .unreadable language (lexError source.path problem)

def codebase (policy : Policy) (paths : List String) (found : List Discovered) : Codebase :=
  ⟨found, pairedHosts policy.foreign paths, orphans policy.foreign paths⟩

def discover (policy : Policy) (files : List SourceFile) : Codebase :=
  let paths := files.map (·.path)
  codebase policy paths (files.filterMap fun file =>
    (languageOf policy.foreign file.path).map (place policy (orphans policy.foreign paths) · file))

def decoded (bytes : ByteArray) : Except String String :=
  match String.fromUTF8? bytes with
  | some text => .ok text
  | none => .error "file is not valid UTF-8 text"

def readSource (root path : FilePath) : IO (Except String String) := do
  match ← (IO.FS.readBinFile path).toBaseIO with
  | .ok bytes => pure (decoded bytes)
  | .error problem => pure (.error ((toString problem).replace (root.toString ++ "/") ""))

def found (policy : Policy) (root : FilePath) (strays : List String) (name : String) : IO (List Discovered) := do
  match languageOf policy.foreign name with
  | none => pure []
  | some language =>
    match ← readSource root (root / name) with
    | .ok code => pure [place policy strays language ⟨name, code⟩]
    | .error message => pure [.unreadable language ⟨name, message⟩]

def vendoredRoot (policy : Policy) (path : String) : Option String :=
  (System.FilePath.mk path).components.head?.filter policy.vendored.contains

def vendoredRoots (policy : Policy) (paths : List String) : List Discovered :=
  (paths.filterMap (vendoredRoot policy)).eraseDups.map fun root => .skipped ⟨root, .vendored⟩

def collect (policy : Policy) (root : FilePath) : IO Codebase := do
  let paths ← root.walkDir fun dir => do pure ((← dir.symlinkMetadata).type != .symlink)
  let mut plain : List FilePath := []
  for path in paths do
    if (← path.symlinkMetadata).type != .symlink then plain := path :: plain
  let names := plain.reverse.map (relative root ·)
  let kept := names.filter fun name => (vendoredRoot policy name).isNone
  let discovered ← kept.flatMapM (found policy root (orphans policy.foreign names))
  pure (codebase policy names (vendoredRoots policy names ++ discovered))

def changesIn (text : String) : Except IntakeError (List Changed) := do
  if text.trimAscii.isEmpty then throw .empty
  let changes ← (parse text).mapError .malformed
  if !changes.isEmpty then pure changes
  else if (text.splitOn "\x1b[").length > 1 then throw .coloured
  else throw .unchanged

def checkable (policy : Policy) (path : String) : Bool :=
  (languageOf policy.foreign path).isSome && (vendoredRoot policy path).isNone

def movedIn (policy : Policy) (path : String) (changed : Changed) : Bool :=
  checkable policy path && changed.origin.any fun origin => !checkable policy origin

def edited (policy : Policy) (changes : List Changed) : List (String × Changed) :=
  changes.filterMap fun changed => changed.path.bind fun path =>
    if changed.hunks == 0 && changed.encoding == .text && !movedIn policy path changed then none else some (path, changed)

def addedLines (policy : Policy) (changes : List Changed) : List AddedLines :=
  (edited policy changes).map fun (path, changed) => ⟨path, if movedIn policy path changed then .every else .only changed.added.toList⟩

inductive Content where
  | text (code : String)
  | binary
  | moved

def content (changed : Changed) : Content :=
  match changed.encoding, changed.hunks with
  | .binary, _ => .binary
  | .text, 0 => .moved
  | .text, _ => .text (String.join (changed.lines.toList.map (· ++ "\n")))

def fromDiff (policy : Policy) (language : Language) (path : String) (changed : Changed) : Discovered :=
  match content changed with
  | .text code => place policy [] language ⟨path, code⟩
  | .binary => .unreadable language ⟨path, "the diff shows the file as binary: send it with git diff --text"⟩
  | .moved => .unreadable language ⟨path, "the diff moves the file here without its content: send it with git diff --no-renames"⟩

def changedSources (policy : Policy) (changes : List Changed) : List (Language × String × Changed) :=
  (edited policy changes).filterMap fun (path, changed) =>
    if (vendoredRoot policy path).isSome then none else (languageOf policy.foreign path).map (·, path, changed)

def rebuild (policy : Policy) (changes : List Changed) : Submission :=
  let found := (changedSources policy changes).map fun (language, path, changed) => fromDiff policy language path changed
  .fragment (vendoredRoots policy ((edited policy changes).map (·.1)) ++ found) (addedLines policy changes)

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
  | .skipped _ => false

def measured (root : FilePath) : Nat → List FilePath → List Entry → IO (List Entry)
  | 0, _, found => pure found
  | _ + 1, [], found => pure found
  | fuel + 1, path :: pending, found => do
    let metadata ← path.symlinkMetadata
    let listed (size : Nat) := if path == root then found else ⟨relative root path, size⟩ :: found
    match metadata.type with
    | .dir => measured root fuel ((← path.readDir).toList.map (·.path) ++ pending) (listed 0)
    | .file | .symlink | .other => measured root fuel pending (listed metadata.byteSize.toNat)

def contentLines (text : String) : List String := (diffLines text).map withoutReturn

def disagreement (root : FilePath) (expected : SourceFile) : IO (Option IntakeError) := do
  let path := root / expected.path
  if !(← path.pathExists) then return some (.missing expected.path)
  if (← path.symlinkMetadata).type == .symlink then return none
  match ← readSource root path with
  | .ok code => pure (if contentLines code == contentLines expected.code then none else some (.differs expected.path))
  | .error _ => pure (some (.differs expected.path))

def extracted (policy : Policy) (archive : FilePath) (expected : List SourceFile) (dir : FilePath) : IO (Except IntakeError Codebase) := do
  let out ← IO.Process.output { cmd := "unzip", args := #["-qq", archive.toString, "-d", dir.toString] }
  let root ← IO.FS.realPath dir
  if let some problem := excess policy.limits ((← measured root (policy.limits.entries + 2) [root] []).reverse) then
    return .error (.oversized problem)
  if out.exitCode != 0 then return .error (.unpack archive out.stderr.trimAscii.toString)
  if let some problem ← expected.findSomeM? (disagreement root) then return .error problem
  return .ok (← collect policy root)

def unpacked (policy : Policy) (archive : FilePath) (expected : List SourceFile) : IO (Except IntakeError Codebase) := do
  let listing ← IO.Process.output { cmd := "unzip", args := #["-Z", "-s", archive.toString] }
  if listing.exitCode > 1 then return .error (.unpack archive (listing.stderr ++ listing.stdout).trimAscii.toString)
  match admitted policy.limits (entries listing.stdout) with
  | .error problem => pure (.error problem)
  | .ok () => IO.FS.withTempDir (extracted policy archive expected)

def caught (wrap : String → IntakeError) (action : IO (Except IntakeError α)) : ExceptT IntakeError IO α := ExceptT.mk do
  match ← action.toBaseIO with
  | .ok result => pure result
  | .error problem => pure (.error (wrap (toString problem)))

def project (policy : Policy) (archive : FilePath) (expected : List SourceFile) : ExceptT IntakeError IO Codebase :=
  caught (.unpack archive) (unpacked policy archive expected)

def changesOf (source : DiffSource) : ExceptT IntakeError IO (List Changed) :=
  caught (.unreadable (sourceName source)) (changesIn <$> diffText source)

def read (policy : Policy) : Input → IO (Except IntakeError Submission)
  | .archive archive => ExceptT.run do
    let codebase ← project policy archive []
    if !codebase.found.any isChecked then throw .nothing
    pure (.project codebase .all)
  | .diff source => (rebuild policy <$> changesOf source).run
  | .scoped archive source => ExceptT.run do
    let changes ← changesOf source
    let sources := changedSources policy changes
    let expected := sources.filterMap fun (_, path, changed) => match content changed with
      | .text code => some ⟨path, code⟩
      | .binary | .moved => none
    let codebase ← project policy archive expected
    let blind := sources.filterMap fun (language, path, changed) => match content changed with
      | .binary => some (fromDiff policy language path changed)
      | .text _ | .moved => none
    let found := codebase.found.filter fun file => !blind.any (·.path == file.path)
    pure (.project { codebase with found := found ++ blind } (.added (addedLines policy changes)))

end Linter.Intake
