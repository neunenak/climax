import Lean

import Climax.Util

inductive Action where
  | SetTrue
  | SetFalse
  | Set
  | Append
  | ShowHelp

structure Argument where
  identifier: String
  long: String
  short: Option Char
  description: String
  required: Bool
  numArguments: Nat
  default: Option String := none
  action: Action := Action.Set

namespace Argument


def flag (name: String) (description: String): Argument := {
  identifier := name
  long := name
  short := none
  description := description
  required := false
  numArguments := 0
  action := Action.SetTrue
  }

def optionString (self: Argument): String := Id.run do
  let mut line := ""
  if let some shortName := self.short then
    line := line.append s!"-{shortName}, "
  else
    line := line.append spaceTab

  line := line.append s!"--{self.long}"
  line := line.append spaceTab

  line := line.append "  "
  line := line.append self.description

   return line

end Argument

