import Data.List (maximumBy)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)

main :: IO ()
main = do
  program <- getLine
  do
    print (part1 program)
    print (part2 program)

-- part 1; always makes me happy to use `cycle` (I espected `steps` to be annoyingly slow and to memoize it)
steps :: Char -> Char -> Int
steps current target =
  1 + length (takeWhile (/= target) afterCurrent)
  where
    afterCurrent = drop 1 (dropWhile (/= current) (cycle "roygbv"))

part1 :: String -> Int
part1 program =
  sum (zipWith steps ('r' : program) program)

-- part 2; greedy robot
type Remaining = Map.Map Char Int

remaining :: String -> Remaining
remaining = Map.fromListWith (+) . map (\c -> (c, 1))

part2 :: String -> Int
part2 program =
  greedyRun 'r' (remaining program)

greedyRun :: Char -> Remaining -> Int
greedyRun current remain =
  case greedyStep current remain of
    Nothing -> 0
    Just target -> steps current target + greedyRun target (removeOne target remain)

greedyStep :: Char -> Remaining -> Maybe Char
greedyStep current remain =
  case Map.keys remain of
    [] -> Nothing
    remains -> Just (maximumBy (comparing (steps current)) remains)

-- I admit I had to ask AI how to do this and you may consider me astonished
removeOne :: Char -> Remaining -> Remaining
removeOne color =
  Map.update decrement color
  where
    decrement 1 = Nothing
    decrement n = Just (n - 1)