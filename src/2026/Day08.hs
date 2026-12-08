module Day08 where

import AOC

format = do
  seed <- "Seed: " *> word <* eol
  start <- "Password start: " *> number <* eol
  length <- "Password length: " *> number <* eol
  pure (seed, start, length)

main = do
  (seed, start, length) <- parseInput format
  let pass = concat (seed:[reverse (take (i + 1) (drop i pass)) | i <- [0..]])
  putStrLn $ take length $ drop (start - 1) pass
