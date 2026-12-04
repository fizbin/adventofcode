import System.Environment (getArgs)
import Control.Monad (foldM)
import Data.Map.Strict qualified as M


needed :: String -> Int
needed barcode = head acceptable
  where
    acceptable = filter isAcceptable [1..]
    isAcceptable iLen = (Nothing /=) $ foldM (isAcceptableRunner iLen) M.empty (zip [0..] barcode)
    isAcceptableRunner :: Int -> M.Map Int Char -> (Int, Char) -> Maybe (M.Map Int Char)
    isAcceptableRunner iLen cmap (idx, ch) = if ch == '?' then Just cmap else case M.lookup (idx `mod` iLen) cmap of
      Nothing -> Just $ M.insert (idx `mod` iLen) ch cmap
      Just c' -> if ch /= c' then Nothing else Just cmap

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc4.in"
          (x : _) -> x
  data1 <- lines <$> readFile filename
  print (sum $ needed <$> data1)
  print (needed $ concat data1)
