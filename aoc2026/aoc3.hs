import Data.Map.Strict qualified as M
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc3.in"
          (x : _) -> x
  data1 <- lines <$> readFile filename
  let zero = 0 :: Int
      grid = M.fromList $ [((i, j), ch) | (i, row) <- zip [zero ..] data1, (j, ch) <- zip [zero ..] row]
      answer1 =
        length
          [ ()
          | ((i, j), ch) <- M.toAscList grid,
            ch == '#',
            side <- [1 .. i],
            Just '#' == M.lookup (i - side, j) grid,
            Just '#' == M.lookup (i, j - side) grid,
            Just '#' == M.lookup (i - side, j - side) grid
          ]
  print answer1
  let answer2 =
        length
          [ ()
          | ((i, j), ch) <- M.toAscList grid,
            ch == '#',
            sideL <- [1 .. j],
            sideU <- [0 .. i],
            Just '#' == M.lookup (i - sideU, j - sideL) grid,
            Just '#' == M.lookup (i - sideU - sideL, j - sideL + sideU) grid,
            Just '#' == M.lookup (i - sideL, j + sideU) grid
          ]
  print answer2
