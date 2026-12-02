{-# LANGUAGE GHC2024 #-}
import Data.Char (isAlpha)
import Data.List (sortBy)

testData = "obbvb"

parse = \case
            'r' -> 0
            'o' -> 1
            'y' -> 2
            'g' -> 3
            'b' -> 4
            'v' -> 5
            _ -> error "invalid input"

parseInput input = map parse (filter isAlpha input)

aces_high d = if d == 0 then 6 else d

dist current next = aces_high $ (next - current) `mod` 6

solve x = snd $ foldl f (0,0) x
  where
    f (pos, d) n = let m = dist pos n in (n, d + m)

solve1 = solve . parseInput

solve2 = solve . reverse . (sortBy (\ a b -> compare (aces_high a) (aces_high b))) . parseInput

main = do
  d <- readFile "input/input2.txt"
  print (solve1 testData)
  print (solve1 d)
  print (solve2 "rybryb")
  print (solve2 d)
