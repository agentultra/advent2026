import Data.List
import Data.List1
import Data.SortedSet
import Data.String

kPermutations : Nat -> List a -> (List (List a))
kPermutations Z _ = [[]]
kPermutations (S k) xs = [ y :: zs | y <- xs, zs <- kPermutations k xs ]

allPermutations : List a -> List (List a)
allPermutations xs = join [ kPermutations n xs | n <- [1..3] ]

data Btn
  = Digit Int
  | Mult Int
  | Div Int
  | Subst Int Int
  | Oct
  | Bksp

test1 : List Btn
test1 = [Digit 9, Mult 9, Div 2, Subst 1 9, Oct, Bksp]

Microwave : Type
Microwave = Int

newMicrowave : Microwave
newMicrowave = 0

maxDisplay : Microwave
maxDisplay = 9999

updateDisplay : Microwave -> Microwave -> Microwave
updateDisplay mw mw' = if mw' > maxDisplay then mw else mw'

pressNum : Int -> Microwave -> Microwave
pressNum d 0 = 0
pressNum d mw = updateDisplay mw (mw * 10 + d)

pressMult : Int -> Microwave -> Microwave
pressMult d mw = updateDisplay mw (mw * d)

pressDiv : Int -> Microwave -> Microwave
pressDiv d mw = updateDisplay mw (mw `div` d)

pressSubst : Int -> Int -> Microwave -> Microwave
pressSubst n m 0 = if n == 0 then m else 0
pressSubst n m mw = go mw 1 0 where
  go : Int -> Int -> Int -> Microwave
  go 0 _ acc = acc
  go remaining place acc =
    let digit = remaining `mod` 10
        digit' = if digit == n then m else digit
    in assert_total $ go (remaining `div` 10) (place * 10) (acc + digit' * place)

pressOct : Microwave -> Microwave
pressOct 0 = 0
pressOct mw = octal mw 1 0 where
  octal : Int -> Int -> Int -> Microwave
  octal 0 _ acc = acc
  octal remaining place acc =
    if place > 1000
    then mw
    else let digit = remaining `mod` 8
         in assert_total $ octal (remaining `div` 8) (place * 10) (acc + digit * place)

pressBksp : Microwave -> Microwave
pressBksp mw = mw `div` 10

press : Btn -> Microwave -> Microwave
press (Digit i) = pressNum i
press (Mult i) = pressMult i
press (Div i) = pressDiv i
press (Subst i j) = pressSubst i j
press Oct = pressOct
press Bksp = pressBksp

pressMany : List Btn -> Microwave -> Microwave
pressMany btns mwave = foldl (\mw, btn => press btn mw) mwave btns

-- [bksp] [2] [9] [0->4] [*9] [/2] [oct] [*6] [1->9]
puzzleInput : List Btn
puzzleInput = [Bksp, Digit 2, Digit 9, Subst 0 4, Mult 9, Div 2, Oct, Mult 6, Subst 1 9]

Solution : Type
Solution = (Int, SortedSet Int)

part1 : List Btn -> Int
part1 btns = fst . foldl sumPresses (0, empty) $ allPermutations btns where
  sumPresses : Solution -> List Btn -> Solution
  sumPresses state [] = state
  sumPresses state@(n, seen) bs = let num = pressMany bs newMicrowave in
    if contains num seen
    then state
    else (n + num, insert num seen)

part2 : List Btn -> Int
part2 buttons = dfs [newMicrowave] (singleton newMicrowave) where
  exploreButton : Microwave -> (List Microwave, SortedSet Microwave) -> Btn -> (List Microwave, SortedSet Microwave)
  exploreButton current (stack, visited) btn = let next = press btn current in
    if contains next visited
    then (stack, visited)
    else (next :: stack, insert next visited)

  dfs : List Microwave -> SortedSet Microwave -> Int
  dfs [] visited = sum visited
  dfs (current :: rest) visited =
    let (stack', visited') = foldl (exploreButton current) (rest, visited) buttons
    in assert_total $ dfs stack' visited'

main : IO ()
main = do
  let solution1 = part1 puzzleInput
  let solution2 = part2 puzzleInput
  putStrLn "Day 05 Part 1: \{show solution1}"
  putStrLn "Day 05 Part 2: \{show solution2}"
