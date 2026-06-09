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


-- `argument "-x" "--full-arg" "description"` (standalone macro, still uses strings)
macro "argument" short:str long:str desc:str : term => do
  let shortStr := short.raw.isStrLit? |>.getD ""
  let longStr  := long.raw.isStrLit?  |>.getD ""
  let descStr  := desc.raw.isStrLit?  |>.getD ""
  let shortName ← parseShortFlag shortStr
  let longName  ← parseLongFlag longStr
  mkArgumentTerm (some shortName) longName descStr

-- `argument "--full-arg" "description"` (standalone macro, still uses strings)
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
syntax "!" ident         : argModifier  -- !required / !optional
syntax "!!"              : argModifier  -- shorthand for !required
syntax "!" ident "=" str : argModifier  -- !default="value"

-- Long flag: "--foo" string literal or bare identifier `foo` (-- prepended automatically)
declare_syntax_cat longArg
syntax str   : longArg
syntax ident : longArg

-- Short flag: -x (dash + single-char identifier)
declare_syntax_cat shortArg
syntax "-" ident : shortArg

-- Single argEntry rule: optional short flag, then long flag
declare_syntax_cat argEntry
syntax "|" (shortArg)? longArg argModifier* str : argEntry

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

private def extractLongName (long : Lean.TSyntax `longArg) : Lean.MacroM String :=
  match long with
  | `(longArg| $s:str)   => parseLongFlag (s.raw.isStrLit?.getD "")
  | `(longArg| $id:ident) => pure id.getId.toString
  | _ => Lean.Macro.throwError "expected long flag name (\"--foo\" or identifier)"

/-- Add several arguments to a parser in a compact block.

    arguments myParser
      | "--chutney" "Generate some chutney"
      | -b "--bananas" !! "Go absolutely bananas"
      | -a arch !default="x86_64" "Architecture" -/
macro "arguments" parser:term entries:argEntry* : term => do
  let init ← `($parser)
  -- argEntry raw structure: [ "|", ("-" ident)?, longArg, argModifier*, str ]
  entries.foldlM (fun acc entry => do
    let eArgs := entry.raw.getArgs
    let shortCharOpt : Option Char ←
      -- eArgs[1] is (shortArg)?: null#[shortArg_node] when present, missing when absent.
      -- getOptional? unwraps the single-child null to give the shortArg node.
      match eArgs[1]!.getOptional? with
      | none => pure none
      | some node =>
          match (⟨node⟩ : Lean.TSyntax `shortArg) with
          | `(shortArg| - $id:ident) =>
              let name := id.getId.toString
              if name.length != 1 then
                Lean.Macro.throwError s!"short flag must be a single character, got \"{name}\""
              else
                pure (some name.front)
          | _ => Lean.Macro.throwError "malformed short flag"
    let longName ← extractLongName ⟨eArgs[2]!⟩
    let mods : Array (Lean.TSyntax `argModifier) := eArgs[3]!.getArgs.map (⟨·⟩)
    let descStr := eArgs[4]!.isStrLit?.getD ""
    let (isRequired, defaultVal) := interpretMods (← processMods mods)
    let argTerm ← mkArgumentTerm shortCharOpt longName descStr isRequired defaultVal
    `(ArgParser.addArgument $acc $argTerm)) init
