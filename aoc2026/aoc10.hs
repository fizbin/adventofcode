{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

import Data.Bifunctor (Bifunctor (..))
import Data.List.Split (splitOn)
import Data.Map.Strict qualified as M
import Dijkstra
import System.Environment (getArgs)

data TravelDir = U | D | L | R deriving (Show, Eq, Ord)

getNeighbors :: (Int, Int) -> [((Int, Int), TravelDir)]
getNeighbors (x, y) = [((x + 1, y), D), ((x, y + 1), R), ((x - 1, y), U), ((x, y - 1), L)]

addDir :: (Num a, Num b, Num c, Num d) => TravelDir -> (a, b, c, d) -> (a, b, c, d)
addDir U (a, b, c, d) = (a + 1, b, c, d)
addDir D (a, b, c, d) = (a, b + 1, c, d)
addDir L (a, b, c, d) = (a, b, c + 1, d)
addDir R (a, b, c, d) = (a, b, c, d + 1)

tot :: (Num a) => (a, a, a, a) -> a
tot (a, b, c, d) = a + b + c + d

dirWise :: (t1 -> t2 -> d) -> (t1, t1, t1, t1) -> (t2, t2, t2, t2) -> (d, d, d, d)
dirWise f (a1, b1, c1, d1) (a2, b2, c2, d2) = (f a1 a2, f b1 b2, f c1 c2, f d1 d2)

getUDLRMap :: M.Map (Int, Int) Char -> M.Map (Int, Int) (Int, Int, Int, Int)
getUDLRMap grid = go sSpots $ M.fromList [(s, (0, 0, 0, 0)) | s <- sSpots]
  where
    sSpots = M.keys $ M.filter (== 'S') grid
    go [] mp = mp
    go border mp =
      let mynbs pt =
            let dhere = mp M.! pt
             in second (`addDir` dhere) <$> getNeighbors pt
          nbs = concatMap mynbs border
          nbs' = filter ((/= '#') . (flip (M.findWithDefault '#') grid) . fst) nbs
          nbs'' = filter ((`M.notMember` mp) . fst) nbs'
          mp' = M.union mp $ M.fromList nbs''
          border' = map fst nbs''
       in go border' mp'

part1 :: [String] -> Int
part1 scen =
  let grid = M.fromList [((x, y), ch) | (x, row) <- zip [0 ..] scen, (y, ch) <- zip [0 ..] row]
      udlrMap = getUDLRMap grid
      robotMap = M.filter (== '@') grid
   in sum $ tot <$> (udlrMap M.!) <$> M.keys robotMap

part2 :: [String] -> Int
part2 scen =
  let grid = M.fromList [((x, y), ch) | (x, row) <- zip [0 ..] scen, (y, ch) <- zip [0 ..] row]
      udlrMap = getUDLRMap grid
      robotMap = M.filter (== '@') grid
      maybeMove (a, b) r@(rx, ry) = let d = (a + rx, b + ry) in if M.findWithDefault '#' d grid == '#' then r else d
      nbsDir rs (a, b) = maybeMove (a, b) <$> rs
      nbs rs = map (nbsDir rs) [(-1, 0), (1, 0), (0, -1), (0, 1)]
      extraCost rs = tot $ foldl' (dirWise max) (0, 0, 0, 0) ((udlrMap M.!) <$> rs)
   in case aStar ((map (,1)) . nbs) (M.keys robotMap) extraCost (all ((== 'S') . (grid M.!))) of
        Just (_, x) -> x
        Nothing -> 0

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc10.in"
          (x : _) -> x
  datalines <- lines <$> readFile filename
  let scenarios = filter ((/= 0) . length) $ splitOn [""] datalines
  print $ product $ part1 <$> scenarios
  print $ product $ part2 <$> scenarios
