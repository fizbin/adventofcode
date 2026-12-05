import Data.Char (isDigit)
import Data.List (nub)
import Data.Set qualified as S
import Numeric (showOct)
import System.Environment (getArgs)
import Text.ParserCombinators.ReadP

-- "A parser of things is a function from strings to a list of pairs of thing and string"

data Button = B {runButton :: Int -> Int}

readB :: ReadP Button
readB = do
  skipSpaces *> between (char '[') (char ']') (digB +++ mulB +++ divB +++ octB +++ bkspB +++ swapB) <* skipSpaces
  where
    readPInt :: ReadP Int
    readPInt = readS_to_P reads
    digB :: ReadP Button
    digB = do
      val <- readPInt
      pure $ B (\x -> x * 10 + val)
    mulB :: ReadP Button
    mulB = char '*' *> do val <- readPInt; pure $ B (* val)
    divB :: ReadP Button
    divB = char '/' *> do val <- readPInt; pure $ B (`div` val)
    octB :: ReadP Button
    octB = string "oct" *> (pure $ B (read . (`showOct` "")))
    bkspB :: ReadP Button
    bkspB = string "bksp" *> (pure $ B (`div` 10))
    swapB :: ReadP Button
    swapB = do
      a <- satisfy isDigit
      _ <- string "->"
      b <- satisfy isDigit
      let repf c = if c == a then b else c
          numf = read . map repf . show
      pure $ B numf

readButtons :: ReadP [Button]
readButtons = many1 readB <* eof

part2 :: [Button] -> IO ()
part2 buttons = print $ sum (go [0] (S.singleton 0))
  where
    go [] r = r
    go border reachable =
      let found = filter (<= 9999) $ concatMap (\b -> map (runButton b) border) buttons
          reachable' = S.union reachable (S.fromList found)
       in go (filter (`S.notMember` reachable) found) reachable'

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc5.in"
          (x : _) -> x
  data1 <- readFile filename
  let parsed = readP_to_S readButtons data1
  case parsed of
    [] -> print "FAILED PARSE!"
    ((buttons, _) : _) -> do
      -- print $ length buttons
      -- print $ zip (words $ takeWhile (/= '\n') data1) (map (($ 1003) . runButton) buttons)
      print $ sum $ nub [runButton f1 (runButton f2 (runButton f3 0)) | f1 <- buttons, f2 <- buttons, f3 <- buttons]
      part2 buttons
