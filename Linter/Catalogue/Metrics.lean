import Linter.Domain

namespace Linter.Catalogue.Metrics

open Linter

def repeatedChar (count : Nat) (c : Char) : String := String.ofList (List.replicate count c)

def longLine : Rule where
  id := ⟨.style, "long-line"⟩
  why := "A long line hides logic past the edge of the screen and in review diffs"
  fix := "Split the line into named steps or wrap it"
  checks := [
    { detector := .lineLength [.haskell, .purescript, .javascript, .lean] [⟨160, .warning⟩, ⟨250, .noGo⟩]
      examples := [
        { bad := [⟨"Bad.hs", s!"name = \"{repeatedChar 170 'a'}\"\n"⟩],
          good := [⟨"Good.hs", s!"name = \"{repeatedChar 100 'a'}\"\n"⟩] },
        { bad := [⟨"Bad.lean", s!"def name := \"{repeatedChar 300 'a'}\"\n"⟩],
          good := [⟨"Good.lean", "def name := \"short\"\n"⟩] }] }]

def denseLine : Rule where
  id := ⟨.style, "dense-line"⟩
  why := "Several conditions or statements on one line are hard to read and to review"
  fix := "Give each condition a name or put each statement on its own line"
  checks := [
    { detector := .fixed .warning (.lineDensity [.haskell, .purescript, .javascript, .lean]
        [.word .identifier "if", .word .symbol "&&", .word .symbol "||", .word .symbol ";"] 3)
      examples := [{ bad := [⟨"Bad.hs", "pick a b c = if a && b || c then 1 else 0\n"⟩],
                     good := [⟨"Good.hs", "pick a b = if a && b then 1 else 0\nlabel = \"if && || ;\"\n"⟩] }] }]

def largeDeclaration : Rule where
  id := ⟨.style, "large-declaration"⟩
  why := "A very large declaration does too many things to understand or test in one piece"
  fix := "Split the declaration into smaller named parts"
  checks := [
    { detector := .fixed .couldBeBetter (.declarationTokens Language.all 300)
      examples := [{ bad := [⟨"Bad.hs", "total = " ++ " + ".intercalate (List.replicate 160 "1") ++ "\n"⟩],
                     good := [⟨"Good.hs", "total = " ++ " + ".intercalate (List.replicate 20 "1") ++ "\n"⟩] }] }]

def unitFactors : List String :=
  ["24", "60", "1000", "1024", "3600", "86400", "1000000", "1048576", "1000000000"].flatMap fun factor => [factor, factor ++ ".0"]

def unitConversion : Conversion := ⟨unitFactors, [.word .symbol "*", .word .symbol "/"]⟩

def constant : Rule where
  id := ⟨.style, "constant"⟩
  why := "The same magic number in many modules drifts apart when one copy changes"
  fix := "Define the number once as a named constant and import it"
  checks := [
    { detector := .fixed .couldBeBetter (.repeatedLiteral [.haskell, .purescript] 3 2 ["0.0", "1.0"] unitConversion)
      examples := [{ bad := [⟨"A.hs", "limit = 4096\n"⟩, ⟨"B.hs", "size = 4096\n"⟩, ⟨"C.purs", "cap = 4096\n"⟩],
                     good := [⟨"A.hs", "limit = 4096\nratio = 1.0\n"⟩, ⟨"B.hs", "size = 4096\nratio = 1.0\n"⟩,
                              ⟨"C.hs", "cap = 1\nratio = 1.0\n"⟩] },
                   { bad := [⟨"A.hs", "batch = 1000\n"⟩, ⟨"B.hs", "limit = 1000\n"⟩, ⟨"C.purs", "cap n = min n 1000\n"⟩],
                     good := [⟨"A.hs", "seconds ms = ms / 1000\n"⟩, ⟨"B.hs", "micros s = s * 1000000\nmillis s = s * 1000\n"⟩,
                              ⟨"C.purs", "elapsed t = t / 1000.0\nday = 24.0 * 60.0 * 60.0 * 1000.0\nkb n = 1000 * n\n"⟩] }] }]

def duplicate : Rule where
  id := ⟨.style, "duplicate"⟩
  why := "A copied declaration has to be fixed in every copy"
  fix := "Keep one definition in a shared module and import it"
  checks := [
    { detector := .fixed .couldBeBetter (.duplicateBody [.haskell, .purescript] 12 ["main", "import", "module"])
      examples := [{ bad := [⟨"A.hs", "double xs = map (\\x -> x * 2 + 1) (filter even xs)\n"⟩,
                             ⟨"B.hs", "twice xs = map (\\x -> x * 2 + 1) (filter even xs)\n"⟩],
                     good := [⟨"A.hs", "double xs = map (\\x -> x * 2 + 1) (filter even xs)\nmain = print (double [1, 2, 3, 4])\n"⟩,
                              ⟨"B.hs", "triple xs = map (\\x -> x * 3 + 1) (filter odd xs)\nmain = print (double [1, 2, 3, 4])\n"⟩] }] }]

def rules : List Rule := [longLine, denseLine, largeDeclaration, constant, duplicate]

end Linter.Catalogue.Metrics
