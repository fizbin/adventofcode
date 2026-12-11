{-# LANGUAGE PartialTypeSignatures #-}

import Control.Monad (foldM, forM_, msum)
import Control.Monad.State (MonadState (..), runState)
import Data.Bifunctor (Bifunctor (first, second))
import Data.Bits (Bits (..))
import Data.Functor (($>))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Word (Word8)
import Debug.Trace
import System.Environment (getArgs)

--
--
--    2
--   1.8
--    4
--

lookIn :: Word8 -> (Int, Int) -> (Int, Int)
lookIn 1 = second (-1 +)
lookIn 2 = first (-1 +)
lookIn 8 = second (1 +)
lookIn 4 = first (1 +)
lookIn x = error $ "Bad direction to look in: " ++ show x

xLateToInt :: Char -> Word8
xLateToInt '.' = 0
xLateToInt '#' = 15
xLateToInt 'J' = 12
xLateToInt '-' = 6
xLateToInt '|' = 9
xLateToInt 'L' = 5
xLateToInt '7' = 10
xLateToInt 'F' = 3
xLateToInt x = error $ "Can't translate to int: " ++ show x

xLateRev :: Word8 -> Char
xLateRev 0 = '.'
xLateRev 15 = '#'
xLateRev 12 = 'J'
xLateRev 6 = '-'
xLateRev 9 = '|'
xLateRev 5 = 'L'
xLateRev 10 = '7'
xLateRev 3 = 'F'
xLateRev _ = '?'

costMap :: M.Map Word8 Int
costMap = M.fromList [(10, 7), (3, 5), (6, 3), (12, 13), (9, 2), (5, 11), (15, 0), (0, 0)]

-- Everything we might want to place
gridShapes :: [Word8]
gridShapes = [12, 6, 9, 5, 10, 3]

isCircuitLoop :: M.Map (Int, Int) Word8 -> (Int, Int) -> Bool
isCircuitLoop grid start = go S.empty [start]
  where
    go _ [] = True
    go seen working =
      let possNext = [lookIn d w | w <- working, let ch = grid M.! w, d <- [1, 2, 4, 8], ch .&. d == 0]
          unvisited = filter (`S.notMember` seen) possNext
          unvisitedFound = map (flip (M.findWithDefault 15) grid) unvisited
          nexts = map fst $ filter (\(_, ch) -> ch /= 15 && ch /= 0) $ zip unvisited unvisitedFound
       in if 0 `elem` unvisitedFound
            then False
            else go (S.union (S.fromList nexts) seen) nexts

fillGridPart2 :: M.Map (Int, Int) Word8 -> M.Map (Int, Int) Word8
fillGridPart2 grid = case go initialDots initialFill of
  Just mp -> mp
  Nothing -> initialFill
  where
    initialFill = fillGridPart1 grid
    initialDots = fst <$> filter (\(_, ch) -> ch == 0) (M.toAscList initialFill)
    findValid' mp dot = filter (\v -> not $ isCircuitLoop (M.insert dot v mp) dot) $ findValid mp dot
    findValid mp dot = filter (isLocallyValid mp dot) gridShapes
    isLocallyValid mp dot =
      let (obstructed, traced) = getObsstructedTraced mp dot
       in \x -> (obstructed .&. x == obstructed) && (traced .&. (15 `xor` x) == traced)
    go [] mp = Just mp
    go [dot] mp = msum $ map (\v -> Just (M.insert dot v mp)) $ findValid mp dot
    go (dot : dots) mp = msum $ map (\v -> go dots (M.insert dot v mp)) $ findValid' mp dot

getObsstructedTraced :: M.Map (Int, Int) Word8 -> (Int, Int) -> (Word8, Word8)
getObsstructedTraced mp loc = (obstructed, traced)
  where
    opp dir = 8 `div` dir
    obstructed =
      foldl'
        (.|.)
        0
        [ if (opp dir .&. M.findWithDefault 15 (lookIn dir loc) mp) /= 0 then dir else 0
        | dir <- [1, 2, 4, 8]
        ]
    traceView 0 = 0
    traceView x = 15 `xor` x
    traced =
      foldl'
        (.|.)
        0
        [ if (opp dir .&. traceView (M.findWithDefault 15 (lookIn dir loc) mp)) /= 0 then dir else 0
        | dir <- [1, 2, 4, 8]
        ]

fillGridPart1 :: M.Map (Int, Int) Word8 -> M.Map (Int, Int) Word8
fillGridPart1 grid = case runState runner True of
  (ans, True) -> ans
  (partial, False) -> fillGridPart1 partial
  where
    runner =
      foldM
        ( \mp (loc, ch) ->
            if ch /= 0
              then pure mp
              else
                let (obstructed, traced) = getObsstructedTraced mp loc
                    traSays = 15 `xor` traced
                    dotrace = id -- trace ("For loc " ++ show loc ++ " obs_says,tra_says is " ++ show (obs_says, tra_says))
                 in dotrace $ case (obstructed `elem` gridShapes, traSays `elem` gridShapes) of
                      (True, _) -> put False $> M.insert loc obstructed mp
                      (_, True) -> put False $> M.insert loc traSays mp
                      _ -> pure mp
        )
        grid
        (M.toList grid)

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc9.in"
          (x : _) -> x
  datal <- lines <$> readFile filename
  let grid =
        M.fromList $
          [ ((x, y), xLateToInt ch)
          | (x, row) <- zip [0 ..] datal,
            (y, ch) <- zip [0 ..] row
          ]
      filled = fillGridPart1 grid
      cost = sum $ map (\((a, b), ch) -> (1 + a + 1000 * b) * (costMap M.! ch)) $ M.toList filled
  print cost
  let filled2 = fillGridPart2 grid
      cost2 = sum $ map (\((a, b), ch) -> (1 + a + 1000 * b) * (costMap M.! ch)) $ M.toList filled2
  -- forM_ (M.toList filled2) $ \((_,b),ch) -> (putStr $ if b==0 then ['\n', xLateRev ch] else [xLateRev ch])
  -- putStrLn ""
  print cost2
