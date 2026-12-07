import Control.Monad (foldM)
import Control.Monad.State.Strict (MonadState (put), runState)
import Data.Bifunctor (Bifunctor (second))
import Data.Functor (($>))
import Data.IntMap.Lazy qualified as IML
import Data.IntMap.Strict qualified as IM
import Data.List (foldl1', tails)
import Data.Maybe (isNothing)
import Data.Set qualified as S
import System.Environment (getArgs)

mkGraph :: [String] -> IM.IntMap (S.Set Int)
mkGraph dataLines =
  let linesParsed :: [(Int, [Int])]
      linesParsed = [(von, read ("[" ++ rst ++ "]")) | line <- dataLines, (von, '-' : rst) <- reads line]
   in IM.fromListWith S.union $
        (second S.fromList <$> linesParsed)
          ++ [(z, S.singleton von) | (von, zu) <- linesParsed, z <- zu]

findEquidistant :: IM.IntMap (S.Set Int) -> [IM.Key] -> Int
findEquidistant graph corners = go $ map S.singleton corners
  where
    go :: [S.Set Int] -> Int
    go [] = error "No corners"
    go (s : ss) =
      let allIntersection = foldl' S.intersection s ss
          expand nbrs = foldl' S.union nbrs (map (\k -> IM.findWithDefault S.empty k graph) $ S.toList nbrs)
          moreStuff = map expand (s : ss)
       in if S.size allIntersection == 1
            then S.findMin allIntersection
            else go moreStuff

manhattanCircle :: (Int, Int) -> Int -> S.Set (Int, Int)
manhattanCircle (cX, cY) rad =
  S.fromList $
    [(cX - rad + off, cY + off) | off <- [0 .. rad]]
      ++ [(cX - rad + off, cY - off) | off <- [0 .. rad]]
      ++ [(cX + rad - off, cY + off) | off <- [0 .. rad]]
      ++ [(cX + rad - off, cY - off) | off <- [0 .. rad]]

manhattan :: (Int, Int) -> (Int, Int) -> Int
manhattan (aX, aY) (bX, bY) = abs (aX - bX) + abs (aY - bY)

distMap :: IM.IntMap (S.Set Int) -> Int -> IM.IntMap Int
distMap graph src = go 0 (S.singleton src) (IM.singleton src 0)
  where
    go _ border dists | S.null border = dists
    go d border dists =
      let border' =
            S.unions ((\k -> IM.findWithDefault S.empty k graph) <$> S.toList border)
              `S.difference` S.fromList (IM.keys dists)
          dists' = IM.union (IM.fromList $ (,d) <$> S.toList border) dists
       in go (d + 1) border' dists'

lightDist :: IM.IntMap (S.Set Int) -> Int -> Int -> Int
lightDist graph = \a b -> distfunc (min a b) (max a b)
  where
    distMapCollection = IML.fromList [(x, distMap graph x) | x <- IM.keys graph]
    distfunc x y = (distMapCollection IM.! x) IM.! y

part2 :: IM.IntMap (S.Set Int) -> IM.IntMap (Int, Int) -> Int -> (Int, Int)
part2 graph known target = go poss0
  where
    dfunc = lightDist graph
    addLight :: Int -> IM.IntMap (S.Set (Int, Int)) -> IM.IntMap (S.Set (Int, Int))
    addLight lightId poss =
      let circle lid = S.unions $ (`manhattanCircle` dfunc lid lightId) `S.map` (poss IM.! lid)
          newPoss = foldl1' S.intersection [circle lid | lid <- IM.keys poss]
       in IM.insert lightId newPoss poss
    reduce :: IM.IntMap (S.Set (Int, Int)) -> IM.IntMap (S.Set (Int, Int))
    reduce poss = case reduce' poss of
      (r', True) -> r'
      (r', False) -> reduce r'
    reduce' :: IM.IntMap (S.Set (Int, Int)) -> (IM.IntMap (S.Set (Int, Int)), Bool)
    reduce' poss = (`runState` True) $ do
      let lightPairs = [(a, b) | (a : rst) <- tails (IM.keys poss), b <- rst]
          newPoss (a, b) =
            let d = dfunc a b
                checkP src = any ((== d) . manhattan src)
                oldA = poss IM.! a
                oldB = poss IM.! b
                adjustPossibility tgtSet aPoss ap = if checkP ap tgtSet then pure aPoss else put False $> S.delete ap aPoss
             in do
                  newAposs <- foldM (adjustPossibility oldB) oldA oldA
                  newBposs <- foldM (adjustPossibility newAposs) oldB oldB
                  pure [(a, newAposs), (b, newBposs)]
      mapUpdates <- concat <$> mapM newPoss lightPairs
      let retval = IM.fromListWith S.intersection mapUpdates
      pure retval
    poss0 = addLight target $ IM.map S.singleton known
    go poss =
      let current = poss IM.! target
          nextLight = minimum [k | k <- IM.keys graph, isNothing (poss IM.!? k)]
       in case S.size current of
            1 -> S.findMin current
            0 -> error "Zeroed"
            _ -> go (reduce $ addLight nextLight poss)

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc6.in"
          (x : _) -> x
  data1 <- lines <$> readFile filename
  let graph = mkGraph data1
      corners = filter (\k -> 2 == S.size (IM.findWithDefault S.empty k graph)) $ IM.keys graph
  print $ findEquidistant graph corners
  let p2ans = part2 graph (IM.fromList [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]) 2026
  putStrLn $ show (fst p2ans) ++ "," ++ show (snd p2ans)