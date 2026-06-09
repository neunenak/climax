import Climax.Parser
import Climax.Argument


private def parseLongFlag (longStr : String) : Lean.MacroM String := do
  unless longStr.startsWith "--" do
    Lean.Macro.throwError
      s!"argument: long flag must start with \"--\", got \"{longStr}\""
  return (longStr.drop 2).toString

private def parseShortFlag (shortStr: String): Lean.MacroM Char := do
  unless shortStr.startsWith "-" && !shortStr.startsWith "--" && shortStr.length == 2 do
    Lean.Macro.throwError
      s!"argument: short flag must be a single character like \"-x\", got \"{shortStr}\""
  return shortStr.toList[1]!

private def mkArgumentTerm
    (shortCharOpt : Option Char) (longName descStr : String)
    (required : Bool := false) (defaultVal : Option String := none) :
    Lean.MacroM (Lean.TSyntax `term) := do
  let nameLit  := Lean.Syntax.mkStrLit longName
  let descLit  := Lean.Syntax.mkStrLit descStr
  let shortTerm ← match shortCharOpt with
    | none   => `(none)
    | some c => let charLit := Lean.Syntax.mkCharLit c; `(some $charLit)
  -- Arguments with a short form take one value; long-only arguments are boolean flags.
  let (numArgsTerm, actionTerm) ← match shortCharOpt with
    | some _ => do pure (← `(1), ← `(Action.Set))
    | none   => do pure (← `(0), ← `(Action.SetTrue))
  let requiredTerm ← if required then `(true) else `(false)
  let defaultTerm ← match defaultVal with
    | none   => `(none)
    | some v => let lit := Lean.Syntax.mkStrLit v; `(some $lit)
  `({ identifier   := $nameLit
      long         := $nameLit
      short        := $shortTerm
      description  := $descLit
      required     := $requiredTerm
      numArguments := $numArgsTerm
      default      := $defaultTerm
      action       := $actionTerm
      : Argument })


-- `argument "-x" "--full-arg" "description"`
macro "argument" short:str long:str desc:str : term => do
  let shortStr := short.raw.isStrLit? |>.getD ""
  let longStr  := long.raw.isStrLit?  |>.getD ""
  let descStr  := desc.raw.isStrLit?  |>.getD ""
  let shortName ← parseShortFlag shortStr
  let longName  ← parseLongFlag longStr
  mkArgumentTerm (some shortName) longName descStr

-- `argument "--full-arg" "description"`
macro "argument" long:str desc:str : term => do
  let longStr := long.raw.isStrLit? |>.getD ""
  let descStr := desc.raw.isStrLit? |>.getD ""
  let longName ← parseLongFlag longStr
  mkArgumentTerm none longName descStr

/- argModifier syntax
!required - marks arg as required
!optional - marks arg as explicitly optional (default behavior)
!! - shorthand for `!required`
!default=<value> - provides a default value
-/
declare_syntax_cat argModifier
syntax "!" ident         : argModifier  -- !required
syntax "!!"              : argModifier  -- shorthand for !required
syntax "!" ident "=" str : argModifier  -- !default="value"

declare_syntax_cat argEntry
syntax "|" str str argModifier* str : argEntry  -- | "-x" "--long-name" mods* "description"
syntax "|" str argModifier* str     : argEntry  -- | "--long-name" mods* "description"

private inductive Mods where
  | Default (s: String)
  | Required
  | Optional

private def processMods (mods : Array (Lean.TSyntax `argModifier)) :
    Lean.MacroM (Array Mods) := do
  if mods.size > 1 then
    Lean.Macro.throwError s!"at most one modifier is allowed per argument, got {mods.size}"
  mods.mapM fun mod => match mod with
    | `(argModifier| ! $name:ident) =>
        match name.getId.toString with
        | "required" => pure Mods.Required
        | "optional" => pure Mods.Optional
        | other      => Lean.Macro.throwError s!"unknown modifier: !{other}"
    | `(argModifier| !!) => pure Mods.Required
    | `(argModifier| ! $name:ident = $v) =>
        match name.getId.toString with
        | "default" => pure (Mods.Default (v.raw.isStrLit?.getD ""))
        | other     => Lean.Macro.throwError s!"unknown modifier: !{other}=\"...\""
    | _ => Lean.Macro.throwError "unexpected argument modifier"

private def interpretMods (mods : Array Mods) : Bool × Option String :=
  mods.foldl (fun (isReq, defVal) mod => match mod with
    | .Required   => (true,  defVal)
    | .Optional   => (false, defVal)
    | .Default s  => (isReq, some s)) (false, none)

/-- Add several arguments to a parser in a compact block.

    arguments myParser
      | "-c" "--chutney" "Generate some chutney"
      | "-b" "--bananas" !! "Go absolutely bananas"
      | "--arch"         !default="x86_64" "Architecture" -/
macro "arguments" parser:term entries:argEntry* : term => do
  let init ← `($parser)
  entries.foldlM (fun acc entry => do
    let argTerm ← match entry with
      | `(argEntry| | $short:str $long:str $mods:argModifier* $desc:str) => do
          let shortStr := short.raw.isStrLit? |>.getD ""
          let longStr  := long.raw.isStrLit?  |>.getD ""
          let descStr  := desc.raw.isStrLit?  |>.getD ""
          let shortChar ← parseShortFlag shortStr
          let longName  ← parseLongFlag longStr
          let (isRequired, defaultVal) := interpretMods (← processMods mods)
          mkArgumentTerm (some shortChar) longName descStr isRequired defaultVal
      | `(argEntry| | $long:str $mods:argModifier* $desc:str) => do
          let longStr := long.raw.isStrLit? |>.getD ""
          let descStr := desc.raw.isStrLit? |>.getD ""
          let longName ← parseLongFlag longStr
          let (isRequired, defaultVal) := interpretMods (← processMods mods)
          mkArgumentTerm none longName descStr isRequired defaultVal
      | _ => Lean.Macro.throwError "unexpected argument entry"
    `(ArgParser.addArgument $acc $argTerm)) init
