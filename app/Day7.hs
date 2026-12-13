{-# LANGUAGE MultilineStrings, OverloadedStrings #-}

import qualified Data.Map as M 
import Data.Attoparsec.Text
import Data.Char (isSpace)
import Control.Applicative ((<|>))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TI


data Position = 
    Absolute (Int, Int) | 
    Relative Text (Int, Int) |
    Between Text Text |
    Outside Text Text
    deriving Show

name = takeWhile1 (not . isSpace)

parsePosition = parseAbsolute <|> parseBetween <|> parseRelative

parseAbsolute = do
    string " is at " 
    x <- decimal
    string "," 
    y <- decimal
    pure $ Absolute (x, y)

parseBetween = do 
    string " is between " 
    from <- name 
    string " and " 
    to <- name
    pure $ Between from to

parseRelative = do
    string " is " 
    dx <- signed decimal 
    string "," 
    dy <- signed decimal 
    string " from " 
    from <- name
    pure $ Relative from (dx, dy)

parseData = do 
    xs <- sepBy parseLine endOfLine
    pure xs

parseLine = do 
    n <- name 
    pos <- parsePosition
    pure (n, pos)

makeMap d = case parseOnly parseData d of
                Right xs -> M.fromList xs
                Left str -> error $ "failed parse: " ++ str

eval g name = case M.lookup name g of
                Just (Absolute (x, y)) -> Just (x,y)
                Just (Relative other (dx, dy)) -> case eval g other of
                                                    Just (x, y) -> Just (x+dx,  y+dy)
                                                    Nothing -> Nothing
                Just (Between from to) -> case (eval g from, eval g to) of
                                            (Just (x1, y1), Just (x2, y2)) -> let
                                                    (dx, dy) = ((x2-x1) `div` 2, (y2-y1) `div` 2)
                                                in
                                                    Just (x1+dx, y1+dy)
                                            _ -> Nothing
                Nothing -> Nothing

solve d = eval (makeMap d) "SHOVEL"

points g = map (\k -> eval g k) (M.keys g)


main = do
    d <- TI.readFile "input/input7.txt"
    let res = makeMap d
    print (solve testData)
    print (solve d)

testData :: Text
testData = """
    A is at 10606,13707
    B is +17,-161 from A
    C is -91,+60 from D
    E is at 10379,13888
    G is +0,-0 from H
    SHOVEL is between F and C
    F is at 9960,13817
    D is between E and B
    """
