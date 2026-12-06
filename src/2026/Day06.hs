module Day06 where

import AOC

import Data.Map qualified as M
import Data.Set qualified as S

format :: Parser (Map Int (Set Int))
format = M.fromList <$> eachLine do
  (,) <$> number <* "-" <*> (S.fromList <$> number `sepBy` ",")

main = do
  input <- parseInput format
  let
    -- the adjacency relation is the symmetric closure of the input
    adj = M.unionWith (<>) input (invRel input)
    connections = length <$> adj
    neighbours c = toList (adj M.! c)
    -- the grid is a square
    size = floor (sqrt (fromIntegral (length adj)))
    mid = size `div` 2
    -- pick an arbitrary cell with 2 connections as the starting corner
    (corner, _) = M.findMin $ M.filter (== 2) connections
    -- run a DFS restricted to cells with at most 3 connections for `size` steps to find an edge
    edge = take size $ map fst $ dfs (\ c -> [n | n <- neighbours c, connections M.! n <= 3]) [corner]
    -- run a BFS with the edge as starting nodes to explore the grid in order
    grid = chunksOf size $ map fst $ bfs neighbours edge
  print $ grid !! mid !! mid
