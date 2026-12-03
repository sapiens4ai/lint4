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

def structuredText : TokenShape :=
  .except (.oneOf (["/", ".", "-", ":"].map (.containing .text ·))) (.containing .text " ")

def constant : Rule where
  id := ⟨.style, "constant"⟩
  why := "The same value copied into several modules drifts apart when one copy changes"
  fix := "Define the value once under a name and import it"
  checks := [
    { detector := .fixed .couldBeBetter (.repeatedLiteral (.kind .number) [.haskell, .purescript, .lean] 2 2 ["0.0", "1.0"])
      examples := [{ bad := [⟨"A.hs", "limit = 4096\n"⟩, ⟨"B.purs", "size = 4096\n"⟩],
                     good := [⟨"A.hs", "limit = 4096\nratio = 1.0\n"⟩, ⟨"B.hs", "size = limit\nratio = 1.0\n"⟩,
                              ⟨"C.hs", "cap = 4\nfloor = 4\n"⟩] },
                   { bad := [⟨"A.lean", "def limit : Nat := 4096\n"⟩, ⟨"B.lean", "def size : Nat := 4096\n"⟩],
                     good := [⟨"A.lean", "def limit : Nat := 4096\n"⟩, ⟨"B.lean", "def size : Nat := limit\n"⟩] }] },
    { detector := .fixed .couldBeBetter (.repeatedLiteral structuredText [.haskell, .purescript, .lean] 2 5 [])
      examples := [{ bad := [⟨"A.purs", "prefix = \"s4.snapshot.\"\n"⟩, ⟨"B.hs", "key = \"s4.snapshot.\"\n"⟩],
                     good := [⟨"Constants.purs", "snapshotPrefix = \"s4.snapshot.\"\nempty = \"\"\n"⟩,
                              ⟨"A.purs", "prefix = snapshotPrefix\nlabel = \"s4\" <> \"s4\"\nempty = \"\"\n"⟩,
                              ⟨"B.purs", "key = \"id\"\nsep = \"/\"\nhint = \"Try again.\"\n"⟩,
                              ⟨"C.hs", "key = \"id\"\nsep = \"/\"\nhint = \"Try again.\"\n"⟩] },
                   { bad := [⟨"A.lean", "def root : String := \"Steams.App\"\n"⟩, ⟨"B.lean", "def own : String := \"Steams.App\"\n"⟩],
                     good := [⟨"A.lean", "def root : String := \"Steams.App\"\n"⟩, ⟨"B.lean", "def own : String := root\n"⟩] }] }]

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
