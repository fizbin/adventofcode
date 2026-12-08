import System.Environment (getArgs)

findTriBase :: Int -> Int
findTriBase target = go 0 hival
  where
    hival = findHival 10
    findHival x = if ((x * (x + 1)) `div` 2) >= target then x else findHival (2 * x)
    go lo hi | hi - lo <= 1 = hi
    go lo hi =
      let mid = (lo + hi) `div` 2
       in if ((mid * (mid + 1)) `div` 2) >= target then go lo mid else go mid hi

part1 :: String -> Int -> Int -> String
part1 seed pstart plen = go 1 seed
  where
    go _ val | length val >= pstart + plen - 1 = take plen $ drop (pstart - 1) val
    go n val = go (n + 1) (val ++ reverse (take n $ drop (n - 1) val))

part2 :: String -> Int -> Int -> String
part2 seed pstart plen = map findChar [pstart - 1 .. pstart - 2 + plen]
  where
    findChar x | x < length seed = seed !! x
    findChar x =
      let stepNum = findTriBase (x + 1 - length seed)
          stepEnd = length seed + ((stepNum * (stepNum + 1)) `div` 2)
       in findChar (stepEnd - x - 2 + stepNum)

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc8.in"
          (x : _) -> x
  datal <- lines <$> readFile filename
  let seed = last $ words (datal !! 0)
  let pstart = read $ last $ words (datal !! 1)
  let plen = read $ last $ words (datal !! 2)
  putStrLn $ part1 seed pstart plen
  putStrLn $ part2 seed (100000000000000 + pstart) plen
