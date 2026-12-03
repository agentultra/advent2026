import Data.Fin
import Data.String
import Data.String.Parser
import Data.Vect
import System.File.ReadWrite

interface Enum (t : Type) (n : Nat) | t where
  values  : Vect n t
  toFin   : t -> Fin n
  fromFin : Fin n -> t
  fromFin k = index k values

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet

Eq Waypoint where
  Red == Red       = True
  Orange == Orange = True
  Yellow == Yellow = True
  Green == Green   = True
  Blue == Blue     = True
  Violet == Violet = True
  _ == _           = False

Enum Waypoint 6 where
  values = [Red, Orange, Yellow, Green, Blue, Violet]

  toFin Red    = 0
  toFin Orange = 1
  toFin Yellow = 2
  toFin Green  = 3
  toFin Blue   = 4
  toFin Violet = 5

Program : Type
Program = List Waypoint

waypoint : Parser Waypoint
waypoint = do
  c <- letter
  case c of
    'r' => pure Red
    'o' => pure Orange
    'y' => pure Yellow
    'g' => pure Green
    'b' => pure Blue
    'v' => pure Violet
    _   => fail $ "Unrecognized Waypoint: \{String.singleton c}"

program : Parser Program
program = many waypoint

testProgram : Program
testProgram = [Orange, Blue, Blue, Violet, Blue]

colours : Program
colours = [Red, Orange, Yellow, Green, Blue, Violet]

len : List a -> Integer
len = natToInteger . length

toEnum : Waypoint -> Integer
toEnum = Fin.finToInteger . toFin

distance : Waypoint -> Waypoint -> Integer
distance from to =
  if from == to
  then len colours
  else ((toEnum to) - (toEnum from)) `mod` (len colours)

part1 : Program -> Integer
part1 = snd . foldl (\(pos, acc), wp => (wp, acc + distance pos wp)) (Red, 0) where

part2Rank : Waypoint -> Nat
part2Rank Red = 0
part2Rank Violet = 1
part2Rank Blue = 2
part2Rank Green = 3
part2Rank Yellow = 4
part2Rank Orange = 5

main : IO ()
main = do
  file <- readFile "input.txt"
  case file of
    Left err => putStrLn $ show err
    Right contents => do
      case parse program contents of
        Left err => putStrLn err
        Right result => do
          let solution1 = part1 $ fst result
          let solution2 = part1 . sortBy (comparing part2Rank) . fst $ result
          putStrLn "Day 2 Part 1: \{show solution1}"
          putStrLn "Day 2 Part 2: \{show solution2}"
