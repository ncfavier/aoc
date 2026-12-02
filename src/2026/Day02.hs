module Day02 where

import AOC

colors = "roygbv"

format :: Parser [Int]
format = many (fromJust . (`elemIndex` colors) <$> oneOf colors) <* eol

travel = sum . (zipWith (\ a b -> (b - a) `mod1` 6) <*> tail) . (0 :)

main = do
  input <- parseInput format
  print $ travel input
  print $ travel $ sortOn (negate . (`mod1` 6)) input
