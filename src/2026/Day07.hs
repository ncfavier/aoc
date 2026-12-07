module Day07 where

import AOC

import Data.Map qualified as M

data Instruction a
  = IsAt Coords
  | IsFrom Coords a
  | IsBetween a a
  deriving (Show, Functor)

format :: Parser (Map String (Instruction String))
format = fmap M.fromList $ eachLine $ (,) <$> word <*> choice
  [ IsAt <$ " is at " <*> coords
  , IsFrom <$ " is " <*> coords <* " from " <*> word
  , IsBetween <$ " is between " <*> word <* " and " <*> word
  ]
  where coords = (,) <$> number <* "," <*> number

showCoords (x, y) = show x <> "," <> show y

follow :: Instruction Coords -> Coords
follow (IsAt c) = c
follow (IsFrom c l) = l + c
follow (IsBetween l1 l2) = (l1 + l2) & each %~ (`div` 2)

main = do
  instructions <- parseInput format
  let coords = löb $ instructions <&> \ ins self -> follow $ (self M.!) <$> ins
  putStrLn $ showCoords $ coords M.! "SHOVEL"
