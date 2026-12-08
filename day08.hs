import Text.Parsec
import Text.Parsec.String (Parser)

main :: IO ()
main = do
  input <- getContents
  case parse passwordSeed "sdtin" input of
    Left err -> print err
    Right parsed -> do
      print (part1 parsed)
      print (part2 parsed)

--- Seed: abcde
--- Password start: 60
--- Password length: 8

data PasswordSeed = PasswordSeed
  { s :: String,
    i :: Integer,
    n :: Integer
  }

number :: Parser Integer
number = read <$> many1 digit

passwordSeed :: Parser PasswordSeed
passwordSeed = do
  _ <- string "Seed: "
  s <- many1 letter
  _ <- newline
  _ <- string "Password start: "
  i <- number
  _ <- newline
  _ <- string "Password length: "
  n <- number
  pure (PasswordSeed {s, i, n})

expandTo :: Int -> String -> String
expandTo target initial = go 1 initial
  where
    go step current
      | length current >= target = current
      | otherwise =
          let chunk = take step (drop (step - 1) current)
           in go (step + 1) (current ++ reverse chunk)

part1 :: PasswordSeed -> String
part1 (PasswordSeed {s, i, n}) =
  let startIndex = fromIntegral i - 1
      count = fromIntegral n
      expanded = (expandTo (startIndex + count) s)
   in take count (drop startIndex expanded)

part2 :: PasswordSeed -> String
part2 (PasswordSeed {s, i, n}) =
  let i' = i + 100000000000000 - 1
   in map (charAt s) [i' .. i' + n - 1]

charAt :: String -> Integer -> Char
charAt seed index
  | index < seedLength = seed !! fromInteger index
  | otherwise =
      let offset = index - seedLength
          step = stepContaining offset
          previousLength = seedLength + triangular (step - 1)
          localPosition = index - previousLength
          sourceIndex = 2 * step - 2 - localPosition
       in charAt seed sourceIndex
  where
    seedLength = toInteger (length seed)

triangular :: Integer -> Integer
triangular k = k * (k + 1) `div` 2

-- Find the smallest step whose appended block ends after offset.
stepContaining :: Integer -> Integer
stepContaining offset = search 1 (offset + 1)
  where
    search low high
      | low >= high = low
      | triangular mid > offset = search low mid
      | otherwise = search (mid + 1) high
      where
        mid = (low + high) `div` 2
