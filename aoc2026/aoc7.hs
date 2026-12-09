{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PartialTypeSignatures #-}

import Control.Monad (foldM)
import Control.Monad.State.Strict
import Data.Char (isAlpha)
import Data.Functor (($>))
import Data.List (tails)
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Set qualified as S
import System.Environment (getArgs)
import Text.ParserCombinators.ReadP qualified as RP
import Debug.Trace (trace, traceM)

data PtInfo
  = Exact String (Int, Int)
  | Relative String (Int, Int) String
  | Between String String String
  deriving (Ord, Eq, Show)

isRelative :: PtInfo -> Bool
isRelative (Relative {}) = True
isRelative _ = False

isBetween :: PtInfo -> Bool
isBetween (Between {}) = True
isBetween _ = False

readPint :: RP.ReadP Int
readPint = RP.optional (RP.char '+') *> RP.readS_to_P reads

readPPtInfo :: RP.ReadP PtInfo
readPPtInfo = readPExact RP.+++ readPRelative RP.+++ readPBetween
  where
    readPExact = do
      name <- RP.munch1 isAlpha
      _ <- RP.string " is at "
      x <- readPint
      _ <- RP.char ','
      y <- readPint
      pure $ Exact name (x, y)
    readPRelative = do
      name <- RP.munch1 isAlpha
      _ <- RP.string " is "
      x <- readPint
      _ <- RP.char ','
      y <- readPint
      _ <- RP.string " from "
      name2 <- RP.munch1 isAlpha
      pure $ Relative name (x, y) name2
    readPBetween = do
      name <- RP.munch1 isAlpha
      _ <- RP.string " is between "
      name2 <- RP.munch1 isAlpha
      _ <- RP.string " and "
      name3 <- RP.munch1 isAlpha
      pure $ Between name name2 name3

parseLine :: String -> PtInfo
parseLine line = case RP.readP_to_S readPPtInfo line of
  ((x, "") : _) -> x
  _ -> error $ "Bad line: " ++ show line

addPt :: (Int, Int) -> (Int, Int) -> (Int, Int)
addPt (a, b) (c, d) = (a + c, b + d)

mulPt :: Int -> (Int, Int) -> (Int, Int)
mulPt a (b, c) = (a * b, a * c)

divPt :: Int -> (Int, Int) -> (Int, Int)
divPt a (b, c) = (b `div` a, c `div` a)

(.+.) :: (Int, Int) -> (Int, Int) -> (Int, Int)
(.+.) = addPt

(.-.) :: (Int, Int) -> (Int, Int) -> (Int, Int)
(.-.) a b = addPt a (mulPt (-1) b)

(.*.) :: Int -> (Int, Int) -> (Int, Int)
(.*.) = mulPt

(./.) :: (Int, Int) -> Int -> (Int, Int)
(./.) = flip divPt

infixl 6 .+., .-.

infixl 7 .*., ./.

runPI :: M.Map String (Int, Int) -> PtInfo -> [(String, (Int, Int))]
runPI _ (Exact nom pt) = [(nom, pt)]
runPI world (Relative von off zu) = case (M.lookup von world, M.lookup zu world) of
  (Nothing, Just sp) -> [(von, off .+. sp)]
  (Just sp, Nothing) -> [(zu, sp .-. off)]
  _ -> []
runPI world (Between mid pA pB) = case (M.lookup mid world, M.lookup pA world, M.lookup pB world) of
  (Nothing, Just sA, Just sB) -> [(mid, (sA .+. sB) ./. 2)]
  (Just sM, Nothing, Just sB) -> [(pA, 2 .*. sM .-. sB)]
  (Just sM, Just sA, Nothing) -> [(pB, 2 .*. sM .-. sA)]
  _ -> []

part1 :: [PtInfo] -> IO ()
part1 infos = go M.empty
  where
    go world = case M.lookup "SHOVEL" world of
      Just sh -> putStrLn $ show (fst sh) ++ "," ++ show (snd sh)
      Nothing -> let worldAdditions = M.fromList $ concatMap (runPI world) infos in go (M.union world worldAdditions)

graphClasses :: [(String, String, (Int, Int))] -> M.Map String (String, (Int, Int))
graphClasses edges = (\x -> trace ("Name count: " ++ show (M.size x)) x) $ go initialClasses initialClassesInv
  where
    initialClasses :: M.Map String String
    initialClasses = M.fromList $ map (\v -> (v, v)) $ S.toList $ S.fromList $ concatMap (\(a, b, _) -> [a, b]) edges
    initialClassesInv :: M.Map String (M.Map String (Int, Int))
    initialClassesInv = M.map (\v -> M.singleton v (0, 0)) initialClasses
    go :: M.Map String String -> M.Map String (M.Map String (Int, Int)) -> M.Map String (String, (Int, Int))
    go classification classificationInv = case runState (goWorker classification classificationInv) True of
      ((classification', cI'), False) -> go classification' cI'
      ((_, ansP), True) -> trace ("component count:" ++ show (M.size ansP))$ M.fromList $ concatMap (\(cs, mems) -> map (\(pt, off) -> (pt, (cs, off))) (M.toList mems)) $ M.toList ansP
    goWorker classes classesInv =
      foldM
        ( \(c, cI) (a, b, off) -> case (M.lookup a c, M.lookup b c) of
            (Just ac, Just bc)
              | ac /= bc ->
                  put False
                    $> let aoff = (cI M.! ac) M.! a
                           boff = (cI M.! bc) M.! b
                           newAoff = off .+. boff .-. aoff
                           newBoffMap = M.union (cI M.! bc) $ (newAoff .+.) <$> (cI M.! ac)
                        in (M.union (bc <$ (cI M.! ac)) c, M.insert bc newBoffMap $ M.delete ac cI)
            _ -> pure (c, cI)
        )
        (classes, classesInv)
        edges

munchRules :: [PtInfo] -> [PtInfo]
munchRules rules = exactRules ++ relativeRules ++ newBetween
  where
    mpExact (Exact "origin" _) = []
    mpExact (Exact nom loc) = [Relative nom loc "origin"]
    mpExact _ = []
    exactRules = [Exact "origin" (0, 0)]
    relativeRules = filter isRelative rules ++ concatMap mpExact rules
    betweenRules = filter isBetween rules
    newBetween = S.toList $ foldl' (flip ($)) (S.fromList betweenRules) bRuleFuncs
    bRuleFuncs :: [S.Set PtInfo -> S.Set PtInfo]
    bRuleFuncs = mapMaybe bRuleFunc [(a, b) | (a : rst) <- tails betweenRules, b <- rst]
    bRuleFunc (Between m1 a1 b1, b@(Between m2 a2 b2)) = (\x -> S.insert x . S.delete b) <$> combineBetween m1 a1 b1 m2 a2 b2
    bRuleFunc _ = Nothing
    relativeEdges = (`concatMap` relativeRules) $ \case
      Relative von off zu -> [(von, zu, off)]
      _ -> []
    gclasses = M.union (graphClasses relativeEdges) (M.fromList $ (\n -> (n, (n, (0, 0)))) <$> concatMap everyPlace rules)
    everyPlace (Exact nom _) = [nom]
    everyPlace (Relative v _ z) = [v, z]
    everyPlace (Between m a b) = [m, a, b]
    combineBetween m1 a1 b1 m2 a2 b2 =
      let (m1c, m1off) = gclasses M.! m1
          (a1c, a1off) = gclasses M.! a1
          (b1c, b1off) = gclasses M.! b1
          (m2c, m2off) = gclasses M.! m2
          (a2c, a2off) = gclasses M.! a2
          (b2c, b2off) = gclasses M.! b2
       in case () of
            ()
              | m1c == m2c && a1c == a2c -> Just $ Relative b1 (2 .*. (m1off .-. m2off) .-. (a1off .-. a2off)) b2
              | m1c == m2c && b1c == b2c -> Just $ Relative a1 (2 .*. (m1off .-. m2off) .-. (b1off .-. b2off)) a2
              | m1c == m2c && b1c == a2c -> Just $ Relative a1 (2 .*. (m1off .-. m2off) .-. (b1off .-. a2off)) b2
              | m1c == m2c && a1c == b2c -> Just $ Relative b1 (2 .*. (m1off .-. m2off) .-. (a1off .-. b2off)) a2
              | a1c == a2c && b1c == b2c -> Just $ Relative m1 ((a1off .-. a2off .+. b1off .-. b2off) ./. 2) m2
              | a1c == b2c && b1c == a2c -> Just $ Relative m1 ((a1off .-. b2off .+. b1off .-. a2off) ./. 2) m2
              | otherwise -> Nothing

xformByRunning :: [PtInfo] -> [PtInfo]
xformByRunning rules = go M.empty
  where
    worldAdditions world = M.fromList $ concatMap (runPI world) rules
    go m =
      let add = worldAdditions m
          m' = M.union add m
       in if M.size m == M.size m' then finalize m else go m'
    finalize world = exactRules world ++ filter (retainedIn world) rules
    exactRules world = map (uncurry Exact) $ M.toList world
    retainedIn world =
      let has x = M.member x world
       in \case
            Exact nom _ | has nom -> False
            Relative v _ z | has v && has z -> False
            Between m a b | has m && has a && has b -> False
            _ -> True

part2 :: [PtInfo] -> IO ()
part2 rules =
  traceM ("Nrules:" ++ show (length rules)) >>
  case mapMaybe isTargetRule rules of
    (a : _) -> putStrLn $ show (fst a) ++ "," ++ show (snd a)
    [] -> part2 (xformByRunning $ munchRules rules)
  where
    isTargetRule (Exact "X" loc) = Just loc
    isTargetRule _ = Nothing

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc7.in"
          (x : _) -> x
  datal <- lines <$> readFile filename
  let parsed = map parseLine datal
  part1 parsed
  part2 parsed
