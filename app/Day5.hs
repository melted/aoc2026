
import qualified Data.Set as S

data Button = Append Int | Times Int | Divide Int | Subst Int Int | Oct | Bksp deriving (Show)

testData = [Append 9, Times 9, Divide 2, Subst 1 9, Oct, Bksp]

myData = [Append 1, Append 7, Times 6, Times 8, Divide 2, Subst 0 3, Subst 1 9, Oct, Bksp]

digits :: Int -> Int -> [Int]
digits base n = go n []
  where
    go :: Int -> [Int] -> [Int]
    go 0 [] = [0]
    go 0 acc = acc
    go m acc = go (m `div` base) ((m `mod` base):acc)

fromDigits xs = foldl' (\acc n -> acc*10+n) 0 xs

subst n k x = if x == n then k else x

action :: Button -> Int -> Int
action (Append n) m = m*10+n
action (Times n) m = n*m
action (Divide n) m = m `div` n
action (Subst n k) m = fromDigits $ map (subst n k) (digits 10 m)
action Oct m = fromDigits (digits 8 m)
action Bksp m = m `div` 10

combs xs = [[]] ++ map (:[]) xs ++ [[a, b] | a <- xs, b <- xs ] ++ [[a, b, c] | a <- xs, b <- xs, c <- xs ]

eval bs = foldl (\n b -> action b n) 0 bs

nums bs = S.fromList (map eval (combs bs))

solve2 buttons = go S.empty $ S.singleton 0
  where
    go checked tc | S.null tc = S.toList checked
    go checked tocheck = let
                            ns = S.filter (valid checked) tocheck
                         in go (S.union checked ns) (makeNew ns)
    valid checked n = n < 10000 && (not $ S.member n checked)
    makeNew nums = foldl' (\acc n -> S.union acc $
                                  S.fromList $ map (\b -> action b n) buttons)
                          S.empty
                          nums

main = do
  print (sum $ nums testData)
  print (sum $ nums myData)
  print (sum $ solve2 testData)
  print (sum $ solve2 myData)
