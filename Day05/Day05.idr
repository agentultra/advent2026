import Data.List
import Data.List1
import Data.String

subsequences : List a -> List (List a)
subsequences xs = [] :: nonEmptySubsequences xs where
  nonEmptySubsequences : List a -> List (List a)
  nonEmptySubsequences [] = []
  nonEmptySubsequences (x :: xs) = [x] :: (foldr (\ys, r => ys :: (x :: ys) :: r) [] (nonEmptySubsequences xs))

combinations : Nat -> List a -> List (List a)
combinations = (. subsequences) . filter . (. length) . (==)

allCombinations : List a -> List (List a)
allCombinations xs = join [ combinations n xs | n <- [1..3] ]

octalDigits : Int -> List Int
octalDigits 0 = [0]
octalDigits n = go (abs n) [] where
  go : Int -> List Int -> List Int
  go 0 acc = acc
  go x acc = assert_total $ go (x `div` 8) ((x `mod` 8) :: acc)

data Btn
  = Digit Int
  | Mult Int
  | Div Int
  | Subst Int Int
  | Oct
  | Bksp

test1 : List Btn
test1 = [Digit 9, Mult 9, Div 2, Subst 1 9, Oct, Bksp]

record Microwave where
  constructor MkMicrowave
  digits : List1 Int

newMicrowave : Microwave
newMicrowave = MkMicrowave $ singleton 0

getNum : Microwave -> Int
getNum (MkMicrowave digits) =
  let reversed : List1 Int = reverse digits
      maybeNum : Maybe Int = parseInteger . joinBy "" . toList $ map show reversed
  in
    case maybeNum of
      Nothing => 0
      Just n  => n

setNum : Int -> Microwave
setNum n = let ns : List Int = map (\c => (ord c) - 48) . reverse . unpack . show $ n in
 case fromList ns of
   Nothing  => newMicrowave
   Just ns' => MkMicrowave ns'

pressNum : Int -> Microwave -> Microwave
pressNum n (MkMicrowave (0 ::: [])) = MkMicrowave $ singleton n
pressNum n (MkMicrowave digits) = MkMicrowave $ n `cons` digits

pressMult : Int -> Microwave -> Microwave
pressMult n (MkMicrowave (0 ::: [])) = newMicrowave
pressMult n mwave = let num = getNum mwave in setNum $ num * n

pressDiv : Int -> Microwave -> Microwave
pressDiv n (MkMicrowave (0 ::: [])) = newMicrowave
pressDiv n mwave = let num = getNum mwave in setNum $ num `div` n

pressSubst : Int -> Int -> Microwave -> Microwave
pressSubst n m (MkMicrowave digits) = MkMicrowave $ map (\x => if x == n then m else x) digits

pressOct : Microwave -> Microwave
pressOct mwave = let num = getNum mwave
                     oct = reverse . octalDigits $ num
                 in case fromList oct of
                   Nothing => newMicrowave
                   Just o  => MkMicrowave o

pressBksp : Microwave -> Microwave
pressBksp (MkMicrowave (_ ::: [])) = MkMicrowave $ singleton 0
pressBksp (MkMicrowave (_ ::: (x :: xs))) = MkMicrowave $ x ::: xs

press : Btn -> Microwave -> Microwave
press (Digit i) = pressNum i
press (Mult i) = pressMult i
press (Div i) = pressDiv i
press (Subst i j) = pressSubst i j
press Oct = pressOct
press Bksp = pressBksp

pressMany : List1 Btn -> Microwave -> Microwave
pressMany btns mwave = foldl (\mw, btn => press btn mw) mwave btns

-- [bksp] [2] [9] [0->4] [*9] [/2] [oct] [*6] [1->9]
puzzleInput : List Btn
puzzleInput = [Bksp, Digit 2, Digit 9, Subst 0 4, Mult 9, Div 2, Oct, Mult 6, Subst 1 9]

-- TODO: Add a SortedMap to only count each result once
part1 : List Btn -> Int
part1 btns = foldl sumPresses 0 $ allCombinations btns where
  sumPresses : Int -> List Btn -> Int
  sumPresses n [] = n
  sumPresses n (b :: bs) = n + (getNum . pressMany (b ::: bs) $ newMicrowave)
