module Day01 where

import AOC

import Data.Map qualified as M

main = do
  input <- parseInput (eachLine number)
  let ids = map fst $ sortOn snd $ M.assocs $ counts input
  print $ product $ take 3 $ reverse ids
  print $ product $ take 3 ids
