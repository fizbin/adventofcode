import Data.Char (isSpace)
import Data.List (maximumBy)
import Data.Map.Strict qualified as M
import System.Environment (getArgs)

colors :: String
colors = "roygbv"

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc2.in"
          (x:_) -> x
  data1 <- takeWhile (not . isSpace) <$> readFile filename
  let colorMap = M.fromList $ zip colors [(0 :: Int) ..]
  let dataAsOffset = map (colorMap M.!) data1
  let move idx off = 6 - ((idx - off) `mod` 6)
  let p1ans = foldl' (\idx off -> idx + move idx off) 0 dataAsOffset
  print p1ans
  let counts = M.fromListWith (+) $ map (, 1 :: Int) dataAsOffset
  let go (idx, cnts) =
        let bestChoice =
              maximumBy (\a b -> move idx a `compare` move idx b) $ M.keys cnts
            nBest = cnts M.! bestChoice
         in ( idx + move idx bestChoice + 6 * (nBest - 1)
            , M.delete bestChoice cnts)
  let goAll (idx, cnts) =
        let (idx', cnts') = go (idx, cnts)
         in if M.null cnts'
              then idx'
              else goAll (idx', cnts')
  print $ goAll (0, counts)
