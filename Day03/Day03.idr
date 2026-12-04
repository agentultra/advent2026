import Data.String
import Data.String.Parser
import Data.Vect

data Cell = Tree | Ground

record Forest (width, height : Nat) where
  constructor MkForest
  cells : Vect height (Vect width Cell)

data AnyForest : Type where
  MkAnyForest : {width, height : Nat} -> Forest width height -> AnyForest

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

parseForest : {width, height : Nat} -> Parser AnyForest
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
