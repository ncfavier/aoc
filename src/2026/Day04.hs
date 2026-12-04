module Day04 where

import AOC

cost :: String -> Sum Int
cost s = head [Sum n | n <- [1..], all (allEqual . filter (/= '?')) $ transpose $ chunksOf n s]

main = do
  barcodes <- lines <$> readInput
  print $ getSum $ mconcat $ cost <$> barcodes
  print $ getSum $ cost $ mconcat  $ barcodes
