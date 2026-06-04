import Climax.Argument

inductive ValueSource where
  | CommandLineLong
  | CommandLineShort
  | Default

instance : ToString ValueSource where
  toString (s: ValueSource): String := match s with
    | .CommandLineLong => "command-line"
    | .CommandLineShort => "command-line-short"
    | .Default => "default"


structure MatchedItem where
  name: String
  shortName: Option Char := none
  valueSource: ValueSource
  value: List String := []
  action: Action

instance : ToString MatchedItem where
  toString (item: MatchedItem): String := Id.run do
    let tb := "\t"
    let mut s := ""

    s := s ++ s!"Match: {item.name}" ++ "\n"
    s := s ++ s!"{tb}source: {item.valueSource}" ++ "\n"
    s := s ++ s!"{tb}value: {item.value}" ++ "\n"
    s := s ++ s!"{tb}action: <action>" ++ "\n"

    return s

structure ArgMatches where
  items: List MatchedItem

namespace ArgMatches

-- Attempt to find a match by name, returning none if no argument was passed
def getMatch? (self: ArgMatches) (name: String) : Option MatchedItem :=
  self.items.find? fun item =>
    item.name = name || item.shortName.map (·.toString) = some name


-- Return an iterator over all matches, in the order they were specified on the command line
def iterMatches (self: ArgMatches) :=
  List.iter self.items

def showHelp (self: ArgMatches) : Bool :=
  self.items.any fun item => match item.action with | .ShowHelp => true | _ => false

end ArgMatches
