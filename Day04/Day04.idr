import Data.IOArray
import Data.List
import Data.Nat
import Data.SortedSet
import Data.String.Parser
import System.File.ReadWrite

data Colour = Red | Orange | Yellow | Green | Blue | Violet | Unknown

Show Colour where
  show Red = "r"
  show Orange = "o"
  show Yellow = "y"
  show Green = "g"
  show Blue = "b"
  show Violet = "v"
  show Unknown = "?"

Eq Colour where
  Red == Red         = True
  Orange == Orange   = True
  Yellow == Yellow   = True
  Green == Green     = True
  Blue == Blue       = True
  Violet == Violet   = True
  Unknown == Unknown = True
  _ == _             = False

Barcode : Type
Barcode = List Colour

contains : Eq a => List a -> a -> Bool
contains [] x = False
contains (y :: xs) x = if y == x then True else contains xs x

parseColour : Parser Colour
parseColour = do
  c <- satisfy (contains ['r', 'o', 'y', 'g', 'b', 'v', '?'])
  case c of
    'r' => pure Red
    'o' => pure Orange
    'y' => pure Yellow
    'g' => pure Green
    'b' => pure Blue
    'v' => pure Violet
    _   => pure Unknown

parseBarcode : Parser Barcode
parseBarcode = some parseColour

parseInput : Parser (List Barcode)
parseInput = parseBarcode `sepBy` char '\n'

test1 : Barcode
test1 = [Red, Green, Blue, Red, Green, Blue, Red, Green, Blue, Red]

test2 : Barcode
test2 = [Unknown, Red, Violet]

test3 : Barcode
test3 = [Unknown, Unknown, Blue, Green, Unknown, Violet, Unknown, Unknown]

valid : Int -> List (Colour, Int) -> IO Bool
valid size ixs = do
  buckets <- newArray size
  go buckets ixs
  where
    go : IOArray Colour -> List (Colour, Int) -> IO Bool
    go _ [] = pure True
    go buckets ((c, ix) :: rest) = do
      let slot = ix `mod` size
      existing <- readArray buckets slot
      case existing of
        Nothing => do
          ignore $ writeArray buckets slot c
          go buckets rest
        Just prev =>
          if prev == c
          then go buckets rest
          else pure False

minCost : Barcode -> IO Int
minCost bc = do
  let indexed = zip bc [0 .. cast (length bc) - 1]
  let known = [ (c, ix) | (c, ix) <- indexed, c /= Unknown ]
  let minSize = max 1 (cast $ length $ nub (map fst known))
  go minSize known
  where
    go : Int -> List (Colour, Int) -> IO Int
    go size known = do
      ok <- valid size known
      if ok then pure size else go (size + 1) known

part1 : List Barcode -> IO Int
part1 bcs = do
  costs <- traverse minCost bcs
  pure $ sum costs

main : IO ()
main = do
  input <- readFile "input.txt"
  case input of
    Left err => putStrLn $ show err
    Right contents => do
      case parse parseInput contents of
        Left err => putStrLn err
        Right (barcodes, _) => do
          solution1 <- part1 barcodes
          putStrLn "Day 4 Part 1: \{show solution1}"

      let flat = pack [ c | c <- unpack contents, c /= '\n' ]
      case parse parseBarcode flat of
        Left err => putStrLn err
        Right (barcode, _) => do
          solution2 <- minCost barcode
          putStrLn "Day 4 Part 2: \{show solution2}"
