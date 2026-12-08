import Control.Monad (replicateM)
import Data.List (nub)
import Data.Set qualified as Set
import Numeric (showOct)
import Text.Parsec
import Text.Parsec.String (Parser)

data Button
  = Append Integer
  | Multiply Integer
  | Divide Integer
  | ReplaceDigit Integer Integer
  | Octal
  | Backspace
  deriving (Eq, Show)

type Display = Integer

-- parse, input like "[*9] [bksp] [oct] [/2] [9] [0->1] [*7] [5] [1->9]"
number :: Parser Integer
number = read <$> many1 digit

button :: Parser Button
button =
  between (char '[') (char ']') $
    choice
      [ Backspace <$ string "bksp",
        Octal <$ string "oct",
        Multiply <$> (char '*' *> number),
        Divide <$> (char '/' *> number),
        try $ do
          from <- number
          _ <- string "->"
          to <- number
          pure (ReplaceDigit from to),
        Append <$> number
      ]

buttons :: Parser [Button]
buttons = sepEndBy1 button space

-- solve
press :: Button -> Display -> Display
press (Append n) display = (display * 10) + n
press (Multiply n) display = display * n
press (Divide n) display = div display n
press (ReplaceDigit from to) display =
  let fromChar = head (show from)
      toChar = head (show to)
   in read [if c == fromChar then toChar else c | c <- show display]
press Octal display = read (showOct display "")
press Backspace display = div display 10

pressButtonsWith :: (Button -> Display -> Display) -> [Button] -> Display
pressButtonsWith f buttons =
  foldl (\display button -> f button display) 0 buttons

part1 :: [Button] -> Integer
part1 buttons =
  let results = map (pressButtonsWith press) (concatMap (`replicateM` buttons) [0 .. 3])
   in sum (nub results)

pressWithCap :: Integer -> Button -> Display -> Display
pressWithCap n button display =
  let result = press button display
   in if result > n then display else result

reachableWith :: (Button -> Display -> Display) -> [Button] -> Set.Set Display
reachableWith applyButton buttons =
  search initial initial
  where
    initial = Set.singleton 0

    search seen frontier
      | Set.null frontier = seen
      | otherwise =
          let next =
                Set.fromList
                  [ applyButton button display
                  | display <- Set.toList frontier,
                    button <- buttons
                  ]
              new = next `Set.difference` seen
           in search (seen `Set.union` new) new

part2 buttons =
  sum (reachableWith (pressWithCap 9999) buttons)

main :: IO ()
main = do
  input <- getLine
  case parse buttons "stdin" input of
    Left err -> print err
    Right parsed -> do
      print (part1 parsed)
      print (part2 parsed)
