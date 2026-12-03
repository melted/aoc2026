{-# LANGUAGE GHC2024 #-}

import qualified Data.Set as S

testData = "#.#.#\n.....\n#.#.#\n.....\n#.#.#\n"

testData2 = "#.###\n.##.#\n##.##\n.#.#.\n.##.#\n"

parseInput d = foldl' f (0,0, S.empty) d
  where
    f (x, y, m) '#' = (x+1, y, S.insert (x, y) m)
    f (x, y, m) '\n' = (0, y+1, m)
    f (x, y, m) _ = (x+1, y, m)

hasSquare points (x, y) m n = ((x+n-m, y+m) `S.member` points) && ((x-m, y+n-m) `S.member` points) && ((x+n-2*m, y+n) `S.member` points)

numSquares points (x, y) = length $ filter id $ map (hasSquare points (x,y) 0) [1..140]

solve d = sum $ map (numSquares m) (S.toList m)
  where
    (_, _, m) = parseInput d

numSquares2 points (x,y) = sum $ map (\r -> length $ filter id $ map (\t -> hasSquare points (x,y) t r) [0..r-1]) [1..140]

solve2 d = sum $ map (numSquares2 m) (S.toList m)
  where
    (_, _, m) = parseInput d


test3 = ".#...\n....#\n.....\n#....\n...#.\n"

main = do
  d <- readFile "input/input3.txt"
  print (solve testData)
  print (solve d)
  print (solve2 testData2)
  print (solve2 d)

