import Data.String
import Data.String.Parser
import Data.Vect
import System.File.ReadWrite
import Decidable.Equality

data Cell = Tree | Ground

Eq Cell where
  Tree == Tree     = True
  Ground == Ground = True
  _ == _           = False

record Forest (width, height : Nat) where
  constructor MkForest
  cells : Vect height (Vect width Cell)

data AnyForest : Type where
  MkAnyForest : {width, height : Nat} -> Forest width height -> AnyForest

fromForest : {m, n : Nat} -> Forest m n -> AnyForest
fromForest = MkAnyForest

record Pos (width, height : Nat) where
  constructor MkPos
  x : Fin width
  y : Fin height

getF : {width, height : Nat} -> Pos width height -> Forest width height -> Cell
getF pos forest = index pos.x (index pos.y forest.cells)

parseCell : Parser Cell
parseCell = do
  c <- satisfy (\c => c == '#' || c == '.')
  case c of
    '#' => pure Tree
    '.' => pure Ground
    _   => fail "Unrecognized: \{String.singleton c}"

parseRow : Parser (List Cell)
parseRow = some parseCell

parseRows : Parser (List (List Cell))
parseRows = parseRow `sepBy` eol where
  eol : Parser Char
  eol = satisfy (\c => c == '\n')

parseForest : Parser AnyForest
parseForest = do
  rows <- parseRows
  case rows of
    []        => fail "Invalid forest: empty"
    (r :: rs) => do
      Just otherRows <- pure $ traverse (toVect (length r)) (fromList rs)
        | Nothing => fail "Invalid forest: inconsistent rows"
      let grid : Vect (S (length rs)) (Vect (length r) Cell) = fromList r :: otherRows
      pure . MkAnyForest $ MkForest grid

testForest1 : Forest 4 4
testForest1 = MkForest
  [ [Tree, Ground, Ground, Tree]
  , [Ground, Tree, Tree, Ground]
  , [Ground, Tree, Tree, Ground]
  , [Tree, Ground, Ground, Tree]
  ]

testForest2 : Forest 5 5
testForest2 = MkForest
  [ [Tree, Ground, Tree, Ground, Tree]
  , [Ground, Ground, Ground, Ground, Ground]
  , [Tree, Ground, Tree, Ground, Ground]
  , [Ground, Ground, Ground, Ground, Ground]
  , [Tree, Ground, Ground, Ground, Tree]
  ]

testForest3 : Forest 5 5
testForest3 = MkForest
  [ [Tree, Ground, Tree, Ground, Tree]
  , [Ground, Ground, Ground, Ground, Ground]
  , [Tree, Ground, Tree, Ground, Tree]
  , [Ground, Ground, Ground, Ground, Ground]
  , [Tree, Ground, Tree, Ground, Tree]
  ]

isSquare : {m, n : Nat} -> Pos m n -> Nat -> Forest m n -> Bool
isSquare pos size (MkForest {width, height} cells) = isJust $ do
  x0 <- natToFin (finToNat pos.x) width
  y0 <- natToFin (finToNat pos.y) height
  x1 <- natToFin (finToNat pos.x + size) width
  y1 <- natToFin (finToNat pos.y + size) height

  let tl = index x0 (index y0 cells)
  let tr = index x1 (index y0 cells)
  let bl = index x0 (index y1 cells)
  let br = index x1 (index y1 cells)

  guard (tl == Tree && tr == Tree && bl == Tree && br == Tree)
  pure ()

squaresUpTo : {m, n : Nat} -> Pos m n -> Nat -> Forest m n -> Nat
squaresUpTo pos maxSize forest =
  let validSizes = [ s | s <- [1..maxSize]
                       , isSquare pos s forest]
  in length validSizes

solution : {m, n : Nat} -> Forest m n -> Nat
solution forest@(MkForest {width, height} cells) =
  sum [ squaresUpTo (MkPos x y) (width + 1) forest
      | x <- List.allFins width, y <- List.allFins height
      , index x (index y cells) == Tree]

main : IO ()
main = do
  input <- readFile "input.txt"
  case input of
    Left err => putStrLn "Could not open file: \{show err}"
    Right raw => case parse parseForest raw of
      Left err => putStrLn err
      Right (MkAnyForest forest, _) => do
        let part1 = solution forest
        putStrLn "Day 1 Part 1: \{show part1}"
