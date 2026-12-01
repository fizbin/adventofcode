import Data.List (mapAccumL, sortOn)
import System.Environment (getArgs)
import Data.Map.Strict qualified as M

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc1.in"
          (x:_) -> x
  datal <- lines <$> readFile filename
  let dataM = M.fromListWith (+) $ map (,1::Int) datal
      idByCount = sortOn snd (M.toList dataM)
      first3 = take 3 idByCount
      last3 = take 3 $ reverse idByCount
      ans :: Int
      ans = product $ map (read . fst) last3
  print ans
  let ans2 :: Int
      ans2 = product $ map (read . fst) first3
  print ans2
