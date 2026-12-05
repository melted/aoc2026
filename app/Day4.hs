import Data.List (transpose, lines)

testData = "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???\n"


chunk _ [] = []
chunk n xs = (take n xs):(chunk n (drop n xs))

acceptable xs = acceptable' Nothing xs
  where
    acceptable' _ [] = True
    acceptable' Nothing ((Just y):ys) = acceptable' (Just y) ys
    acceptable' (Just x) ((Just y):ys) | x == y = acceptable' (Just y) ys
    acceptable' x (Nothing:ys) = acceptable' x ys
    acceptable' _ _ = False

isGood xs = all acceptable ts
  where
    ts = transpose xs

eval n w = isGood (chunk n w)

score w = score' 1
  where
    score' n | n == length w = n
    score' n = if eval n w then n else score' (n+1)

parseChar '?' = Nothing
parseChar x = Just x

parseWord = map parseChar

solve d = sum (map score (map parseWord (lines d)))

solve2 d = score (parseWord (filter (/= '\n') d))

main = do
  d <- readFile "input/input4.txt"
  print (solve testData)
  print (solve d)
  print (solve2 testData)
  print (solve2 d)

