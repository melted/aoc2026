module Main (main) where

import qualified Data.IntMap as I
import Data.List (sortBy)

testData = [57, 57, 55, 57,76,78,57, 45,43,78,43, 76,43,78,57, 45,57,76,43, 43, 76]

parseInput :: String -> [Int]
parseInput x = map read (lines x)

histogram :: [Int] -> I.IntMap Int
histogram xs = I.fromListWith (+) (map (\x -> (x, 1)) xs)

sortedAssocs x = (sortBy (\(_, a) (_,b) -> compare a b) (I.assocs h))
  where
    h = histogram x

solve1 x = product top3
  where
    top3 = map fst $ take 3 (reverse $ sortedAssocs x)

solve2 x = product bottom3
  where
    h = histogram x
    bottom3 = map fst $ take 3 $ sortedAssocs x

main :: IO ()
main = do
  d <- readFile "input/input1.txt"
  let nums = parseInput d
  print (solve1 testData)
  print (solve1 nums)
  print (solve2 testData)
  print (solve2 nums)
