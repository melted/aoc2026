import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.List as L
import Debug.Trace
import Data.Maybe

split c xs = reverse $ foldl' f [] xs
    where
        f (y:ys) ch | c == ch = []:y:ys
        f [] ch = [[ch]]
        f (y:ys) ch = (y++[ch]):ys -- suboptimal

parseLine :: String -> [(Int, Int)]
parseLine ls = zip (repeat n) ms ++ zip ms (repeat n)
    where
     [a, b] = split '-' ls
     t = split ',' b
     n :: Int = read a
     ms :: [Int] = map read t

parse d = M.fromListWith (++) $ map f $ concatMap parseLine (lines d)
    where
        f (a, b) = (a, [b])

makeGrid g = nextLine [] (M.keysSet g)
    where
        edges n = M.filter (\x -> length x <= n) g
        corners = edges 2
        sides = edges 3
        firstLine = go []
            where
                go [] = go [head $ M.keys corners]
                go [c] = go [head $ g M.! c, c]
                go acc@(x:y:_) = let
                                    next = head $ filter (\c -> M.member c sides && c /= y) (g M.! x)
                                  in
                                    if M.member next corners then (next:acc) else go (next:acc)
        nextLine [] remaining = nextLine [firstLine] (remaining S.\\ (S.fromList firstLine))
        nextLine acc remaining | remaining == S.empty = acc
        nextLine acc@(x:_) remaining = nextLine (next:acc) (remaining S.\\ (S.fromList next))
            where
                next = map (\c -> head $ filter (\b -> S.member b remaining) (g M.! c)) x


testData = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"

solve d = center
   where
    grid = makeGrid (parse d)
    h = length grid
    w = length (head grid)
    middle = grid !! (h `div` 2)
    center = middle !! (w `div` 2)

findId n g = map (\(a, Just b) -> (a, b)) $ filter (isJust . snd) $ zip [0..] $ map (L.elemIndex n) g 

main = do
    d <- readFile "input/input6.txt"
    let g = parse d
    let grid = makeGrid g
    print $ solve d 
