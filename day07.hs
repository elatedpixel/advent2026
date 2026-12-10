import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Text.Parsec
import Text.Parsec.String (Parser)

main :: IO ()
main = do
  input <- getContents
  case parse (sepEndBy instruction newline) "stdin" input of
    Left err -> print err
    Right instructions -> do
      print (part1 (Map.fromList instructions))
      print (part2 instructions)

part1 :: Tree -> Point
part1 tree = resolve tree "SHOVEL"

part2 :: [(Name, Instruction)] -> Point
part2 instructions =
  let known = Map.fromList [(subject, point) | (subject, At point) <- instructions]
   in (0, 0)

resolve :: Tree -> Name -> Point
resolve tree target =
  case tree Map.! target of
    At point -> point
    Offset (dx, dy) origin ->
      let (x, y) = resolve tree origin
       in (x + dx, y + dy)
    Between left right ->
      let (lx, ly) = resolve tree left
          (rx, ry) = resolve tree right
       in (div (lx + rx) 2, div (ly + ry) 2)

type Name = String

type Point = (Integer, Integer)

type Tree = Map Name Instruction

data Instruction
  = At Point
  | Offset Point Name
  | Between Name Name
  deriving (Eq, Show)

instructionAt :: Parser Instruction
instructionAt = do
  _ <- string "at "
  x <- signedNumber
  _ <- char ','
  y <- signedNumber
  pure (At (x, y))

instructionOffset :: Parser Instruction
instructionOffset = do
  dx <- signedNumber
  _ <- char ','
  dy <- signedNumber
  _ <- string " from "
  origin <- name
  pure (Offset (dx, dy) origin)

instructionBetween :: Parser Instruction
instructionBetween = do
  _ <- string "between "
  a <- name
  _ <- string " and "
  b <- name
  pure (Between a b)

name :: Parser Name
name = many1 upper

number :: Parser Integer
number = read <$> many1 digit

signedNumber :: Parser Integer
signedNumber = do
  sign <- optionMaybe (oneOf "+-")
  magnitude <- number
  pure $ case sign of
    Just '-' -> negate magnitude
    _ -> magnitude

instruction :: Parser (Name, Instruction)
instruction = do
  subject <- name
  _ <- string " is "
  body <-
    choice
      [ instructionAt,
        instructionOffset,
        instructionBetween
      ]
  pure (subject, body)
