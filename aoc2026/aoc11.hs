{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

import System.Environment (getArgs)
import Text.ParserCombinators.ReadP (ReadP, (+++))
import Text.ParserCombinators.ReadP qualified as RP
import Prelude hiding (splitAt)
import Data.Bifunctor (Bifunctor(..))
import Control.Monad (forM)

data Instr = Shift Int | NegateShift Int deriving (Show)

data Icond = LessThan Int | GreaterThan Int deriving (Show)

data InstrLine = IL Instr (Maybe Icond) deriving (Show)

readPIL :: ReadP InstrLine
readPIL = IL <$> readPInstr <*> (RP.skipSpaces *> RP.option Nothing (Just <$> readPIcond)) <* RP.skipSpaces <* RP.eof
  where
    readPInt :: ReadP Int
    readPInt = RP.readS_to_P reads
    readPInstr :: ReadP Instr
    readPInstr = (RP.string "acc = acc + " *> (Shift <$> readPInt)) +++ (RP.string "acc = " *> (NegateShift <$> readPInt) <* RP.string " - acc")
    readPIcond :: ReadP Icond
    readPIcond = (RP.string "if acc > " *> (GreaterThan <$> readPInt)) +++ (RP.string "if acc < " *> (LessThan <$> readPInt))

part1 :: [InstrLine] -> Int
part1 = foldl' evalLine 2026
  where
    evalLine :: Int -> InstrLine -> Int
    evalLine acc (IL instr mcond) = case mcond of
      Just (GreaterThan x) | acc <= x -> acc
      Just (LessThan x) | acc >= x -> acc
      _ -> case instr of
        Shift v -> v + acc
        NegateShift v -> v - acc

-- | A set of accumulator values
-- The fundamental things one can do with a set of accumulator values are:
-- *) Ask how many things the set contains
-- *) Merge two AccSets
-- *) Given an int x, split an AccSet into two AccSets (l.t. x, g.eq. x)
-- *) shift everything in an AccSet by a values (i.e. do acc = acc + X)
-- *) negate everything in a AccSet and shift it (i.e. do acc = X - acc)
-- *) If it isn't empty, ask what the minimum and maximum values it contains are
data AccSet
  = Empty
  | Single {acVal :: Int}
  | Tree
      { acCount :: Int,
        acBounds :: (Int, Int),
        acLeft :: (Bool, Int, AccSet),
        acRight :: (Bool, Int, AccSet)
      }

-- When I have a Tree, the two children are AccSets that are waiting
-- for me to possibly apply 'shift' or 'negateShift' operations to
-- them. (the members are (shouldNegate, shiftAmount, ChildAccSet))
-- In the middle of "merge" and "shift" operations, you'll see me
-- apply those pending actions with a function called "reify".
--
-- The class constraint I follow is (maxVal (reify acLeft)) < (minVal (reify acRight))

count :: AccSet -> Int
count Empty = 0
count Single {} = 1
count Tree {acCount = c} = c

minVal :: AccSet -> Int
minVal Empty = error "minval Empty"
minVal Single {..} = acVal
minVal Tree {..} = fst acBounds

maxVal :: AccSet -> Int
maxVal Empty = error "maxval Empty"
maxVal Single {..} = acVal
maxVal Tree {..} = snd acBounds

shift :: Int -> AccSet -> AccSet
shift _ Empty = Empty
shift x Single {..} = Single (x + acVal)
shift x Tree {..} =
  let (lneg, lshift, ltree) = acLeft
      (rneg, rshift, rtree) = acRight
   in Tree
        { acCount = acCount,
          acBounds = bimap (x+) (x+) acBounds,
          acLeft = (lneg, x + lshift, ltree),
          acRight = (rneg, x + rshift, rtree)
        }

negateShift :: Int -> AccSet -> AccSet
negateShift _ Empty = Empty
negateShift x Single {..} = Single (x - acVal)
negateShift x Tree {..} =
  let (lneg, lshift, ltree) = acLeft
      (rneg, rshift, rtree) = acRight
   in Tree
        { acCount = acCount,
          acBounds = (x - snd acBounds, x - fst acBounds),
          acLeft = (not rneg, x - rshift, rtree),
          acRight = (not lneg, x - lshift, ltree)
        }

merge :: AccSet -> AccSet -> AccSet
merge acs Empty = acs
merge Empty acs = acs
merge a@(Single x) b@(Single y) = case compare x y of
  EQ -> a
  LT -> Tree {acCount = 2, acBounds = (x, y), acLeft = (False, 0, a), acRight = (False, 0, b)}
  GT -> Tree {acCount = 2, acBounds = (y, x), acLeft = (False, 0, b), acRight = (False, 0, a)}
merge a b
  | maxVal a < minVal b =
      Tree
        { acCount = count a + count b,
          acBounds = (minVal a, maxVal b),
          acLeft = (False, 0, a),
          acRight = (False, 0, b)
        }
  | maxVal b < minVal a =
      Tree
        { acCount = count a + count b,
          acBounds = (minVal b, maxVal a),
          acLeft = (False, 0, b),
          acRight = (False, 0, a)
        }
merge a@(Single {}) b@(Tree {}) = merge b a
merge (Tree {..}) b =
  let splitPoint = minVal realRight
      realRight = reify acRight
      realLeft = reify acLeft
      reify (neg, sft, tree) = if neg then negateShift sft tree else shift sft tree
   in case splitAt splitPoint b of
        (Empty, b') ->
          let nr = merge b' realRight
              (_, _, ltree) = acLeft
           in Tree
                { acCount = count ltree + count nr,
                  acBounds = (fst acBounds, maxVal nr),
                  acLeft = acLeft,
                  acRight = (False, 0, nr)
                }
        (b', Empty) ->
          let nl = merge b' realLeft
              (_, _, rtree) = acRight
           in Tree
                { acCount = count rtree + count nl,
                  acBounds = (minVal nl, snd acBounds),
                  acLeft = (False, 0, nl),
                  acRight = acRight
                }
        (bl, br) ->
          let nl = merge bl realLeft
              nr = merge br realRight
           in Tree
                { acCount = count nl + count nr,
                  acBounds = (minVal nl, maxVal nr),
                  acLeft = (False, 0, nl),
                  acRight = (False, 0, nr)
                }

-- | Splits into (less than x, geq x)
splitAt :: Int -> AccSet -> (AccSet, AccSet)
splitAt _ Empty = (Empty, Empty)
splitAt x a@(Single y)
  | x > y = (a, Empty)
  | otherwise = (Empty, a)
splitAt boundary b@Tree {..}
  | boundary <= minVal b = (Empty, b)
  | boundary > maxVal b = (b, Empty)
  | otherwise =
      let (ll, lr) = splitAt boundary (reify acLeft)
          (rl, rr) = splitAt boundary (reify acRight)
       in (merge ll rl, merge lr rr)
  where
    reify (neg, sft, tree) = if neg then negateShift sft tree else shift sft tree

part2 :: [InstrLine] -> Int
part2 = count . foldr evalReverse (Single 2026)
  where
    evalReverse :: InstrLine -> AccSet -> AccSet
    evalReverse (IL (Shift x) Nothing) ac = shift (-x) ac
    evalReverse (IL (NegateShift x) Nothing) ac = negateShift x ac
    evalReverse (IL instr (Just (GreaterThan x))) ac =
      let base = evalReverse (IL instr Nothing) ac
          (preserved, _) = splitAt (x + 1) ac
          (_, base') = splitAt (x + 1) base
       in merge preserved base'
    evalReverse (IL instr (Just (LessThan x))) ac =
      let base = evalReverse (IL instr Nothing) ac
          (_, preserved) = splitAt x ac
          (base', _) = splitAt x base
       in merge preserved base'

main :: IO ()
main = do
  args <- getArgs
  let filename =
        case args of
          [] -> "aoc11.in"
          (x : _) -> x
  datal <- lines <$> readFile filename
  let preProgram = map (RP.readP_to_S readPIL) datal
  program <- forM preProgram $ \case
    (x, "") : _ -> pure x
    s -> ioError $ userError ("unparseable input: " ++ show s)
  print $ part1 program
  print $ part2 program