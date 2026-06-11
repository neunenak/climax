import Climax

def cliArgs: ArgParser :=
  let argParser := ArgParser.new "climax-example"
  arguments argParser
    | -f "--food" "Enter the name of a foodstuff"
    | "--some-complex-arg" "This sets something complex"
    | "--has-default" !default="garbonzo" "This arg has a default value"


def main (args: List String): IO Unit := do

  let parser := cliArgs
  let cliMatches <- parser.run args

  if args.isEmpty then
    IO.println s!"This program demonstrates a simple use of the climax command line argument parsing library. Try passing in --help"
    IO.Process.exit 1

  for item in cliMatches.iterMatches do
    IO.println <| toString item







