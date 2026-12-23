{-# LANGUAGE RecordWildCards #-}

import Control.Monad (forM_)
import Data.Bifunctor (Bifunctor (..))
import Data.Char (isSpace)
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Debug.Trace
import System.Environment (getArgs)
import Text.ParserCombinators.ReadP (ReadP)
import Text.ParserCombinators.ReadP qualified as RP

data Room = Rm
  { stdRoom :: [String],
    recurseRoom :: [String],
    name :: Char
  }
  deriving (Show)

readPRoom :: ReadP Room
readPRoom = do
  name <- RP.string "Room \"" *> RP.satisfy (const True) <* RP.string "\":\n\n"
  recurse <- RP.many1 readNonBlankLine
  _ <- RP.satisfy (== '\n')
  std <- RP.many1 readNonBlankLine
  _ <- RP.many (RP.satisfy isSpace)
  RP.eof
  pure $ Rm {stdRoom = std, recurseRoom = recurse, name = name}
  where
    readNonBlankLine = RP.munch1 (/= '\n') <* RP.optional (RP.char '\n')

parseRoom :: String -> Room
parseRoom str = case (RP.readP_to_S readPRoom str) of
  ((x, "") : _) -> x
  y -> error (show y ++ "Bad parse")

type AnsType = (Int, Int, Map Char (Map (Int, Int) (Map (Int, Int) Int)))

level0 :: [Room] -> AnsType
level0 rooms = (height, width, M.fromList [(name, findPaths stdRoom) | Rm {..} <- rooms])
  where
    width = length (head $ stdRoom $ head rooms)
    height = length (stdRoom $ head rooms)
    findPaths grid =
      let gridMap = M.fromList [((x, y), ch) | (x, row) <- zip [0 ..] grid, (y, ch) <- zip [0 ..] row]
          onBorder (x, y) = (x == 0) || (y == 0) || (x == height - 1) || (y == width - 1)
          borderExits = fst <$> filter (\(a, b) -> onBorder a && b == '.') (M.toList gridMap)
          bmap pt = M.filterWithKey (\pt' d -> d > 0 && onBorder pt') $ findDMap gridMap M.empty [(pt, 0)]
       in M.filter (not . M.null) $ bmap <$> M.fromList [(e, e) | e <- borderExits]
    nbs (x, y) = [(x + 1, y), (x, y + 1), (x - 1, y), (x, y - 1)]
    findDMap :: Map (Int, Int) Char -> Map (Int, Int) Int -> [((Int, Int), Int)] -> Map (Int, Int) Int
    findDMap _ soFar [] = soFar
    findDMap gridMap soFar border =
      let f (sofar', border') (pt, d) = case (M.lookup pt gridMap, M.lookup pt sofar') of
            (Just '.', Just x) | x <= d -> (sofar', border')
            (Just '.', _) -> (M.insert pt d sofar', ((,1 + d) <$> nbs pt) ++ border')
            _ -> (sofar', border')
          (nSofar, nBorder) = foldl' f (soFar, []) border
       in findDMap gridMap nSofar nBorder

levelUp :: [Room] -> AnsType -> AnsType
levelUp rooms (pHeight, pWidth, pMap) = (fullHeight, fullWidth, M.fromList [(name, findPaths recurseRoom) | Rm {..} <- rooms])
  where
    width = length (head $ recurseRoom $ head rooms)
    height = length (recurseRoom $ head rooms)
    fullHeight = height * pHeight
    fullWidth = width * pWidth
    findPaths recurseRoom =
      let onBorder (x, y) = (x == 0) || (y == 0) || (x == fullHeight - 1) || (y == fullWidth - 1)
          coarsePoints = [((x, y), ch) | (x, row) <- zip [0 ..] recurseRoom, (y, ch) <- zip [0 ..] row]
          finePoints = [(pHeight * cx + px, pWidth * cy + py) | ((cx, cy), ch) <- coarsePoints, (px, py) <- M.keys (pMap M.! ch)]
          borderExits = filter onBorder finePoints
          nbs (x, y) =
            let (divX, modX) = divMod x pHeight
                (divY, modY) = divMod y pWidth
                lowerChar = (recurseRoom !! divX) !! divY
                forcedNbs =
                  [(x - 1, y) | modX == 0 && divX > 0]
                    ++ [(x, y - 1) | modY == 0 && divY > 0]
                    ++ [(x + 1, y) | modX == pHeight - 1 && divX < height - 1]
                    ++ [(x, y + 1) | modY == pWidth - 1 && divY < width - 1]
                mapNbs = map (\((x', y'), d) -> ((divX * pHeight + x', divY * pWidth + y'), d)) $ M.toList $ M.findWithDefault M.empty (modX, modY) $ M.findWithDefault M.empty lowerChar pMap
             in ((,1) <$> forcedNbs) ++ mapNbs
          findDMap :: Map (Int, Int) Int -> [((Int, Int), Int)] -> Map (Int, Int) Int
          findDMap soFar [] = soFar
          findDMap soFar border =
            let f (sofar', border') (pt, d) = case (M.lookup pt sofar') of
                  Just x | x <= d -> (sofar', border')
                  _ -> (M.insert pt d sofar', (second (d +) <$> nbs pt) ++ border')
                (nSofar, nBorder) = foldl' f (soFar, []) border
             in findDMap nSofar nBorder
          bmap pt = M.filterWithKey (\pt' d -> d > 0 && onBorder pt') $ findDMap M.empty [(pt, 0)]
       in M.filter (not . M.null) $ bmap <$> M.fromList [(e, e) | e <- borderExits]

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc12.in"
          (x : _) -> x
  input <- readFile filename
  let scenarios = map parseRoom $ splitOn "\n\n\n" input
  -- forM_ scenarios $ \scen -> if (name scen) /= 'T' then (pure ()) else do
  --   print $ name scen
  --   putStrLn $ intercalate "\n" (recurseRoom scen)
  --   putStrLn $ intercalate "\n" (stdRoom scen)
  -- print (level0 scenarios)
  let final = iterate (levelUp scenarios) (level0 scenarios) !! 9
      snd3 (_, y, _) = y
      thd3 (_, _, z) = z
      topT = (thd3 final) M.! 'T'
      fromLeft = M.filterWithKey (\(_, y) _ -> y == 0) topT
      finalWidth = snd3 final
      toRight = M.map (M.filterWithKey (\(_, y) _ -> y + 1 == finalWidth)) fromLeft
      mindistance = minimum $ concatMap M.elems (M.elems toRight)
  print mindistance
