import Data.List
import Data.SortedMap
import Data.String.Parser
import System.File.ReadWrite

Id : Type
Id = Integer

testInput : List Id
testInput =
  [ 57
  , 57
  , 55
  , 57
  , 76
  , 78
  , 57
  , 45
  , 43
  , 78
  , 43
  , 76
  , 43
  , 78
  , 57
  , 45
  , 57
  , 76
  , 43
  , 43
  , 76
  ]

countIds : List Id -> SortedMap Id Integer
countIds = go (SortedMap.empty) where
  updateCount : Maybe Integer -> Maybe Integer
  updateCount Nothing = Just 1
  updateCount (Just x) = Just (x + 1)

  go : SortedMap Id Integer -> List Id -> SortedMap Id Integer
  go counts [] = counts
  go counts (x :: xs) = go (SortedMap.update updateCount x counts) xs

countDesc : (Integer, Integer) -> (Integer, Integer) -> Ordering
countDesc (_, y1) (_, y2) = case compare y1 y2 of
  EQ => EQ
  GT => LT
  LT => GT

countAsc : (Integer, Integer) -> (Integer, Integer) -> Ordering
countAsc = compare `on` snd

mostCommon
 : Nat
 -> ((Integer, Integer) -> (Integer, Integer) -> Ordering)
 -> SortedMap Id Integer
 -> List Id
mostCommon n srt = List.take n . map fst . List.sortBy srt . SortedMap.toList

inputParser : Parser (List Integer)
inputParser = integer `sepBy` char '\n'

part1 : IO ()
part1 = do
  file <- readFile "Day01/input.txt"
  case file of
    Left err => putStrLn $ show err
    Right contents => do
      case parse inputParser contents of
        Left err => putStrLn err
        Right result => do
          let solution1 = foldl (*) 1 . mostCommon 3 countDesc . countIds $ fst result
          let solution2 = foldl (*) 1 . mostCommon 3 countAsc . countIds $ fst result
          putStrLn "Day 1 Part 1: \{show solution1}"
          putStrLn "Day 1 Part 2: \{show solution2}"
