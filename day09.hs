import Text.Parsec
import Text.Parsec.String (Parser)



-- types
----------------------------------------------------------------------
data Grid = Grid
  { tiles :: [[Tile]],
    width :: Int,
    height :: Int
  }

data Tile
  = Obstruction
  | Unknown
  | Trace Shape

data Shape
  = Vertical
  | Horizontal
  | DownRight
  | DownLeft
  | UpRight
  | UpLeft

-- parsers
----------------------------------------------------------------------
tile :: Parser Tile
tile =
  choice
    [ Obstruction <$ char '#',
      Unknown <$ char '.',
      Trace Vertical <$ char '|',
      Trace Horizontal <$ char '-',
      Trace DownRight <$ char 'F',
      Trace DownLeft <$ char '7',
      Trace UpRight <$ char 'L',
      Trace UpLeft <$ char 'J'
    ]

grid :: Parser Grid
grid = do
  rows <- sepEndBy1 (many1 tile) newline
  case rows of
    firstRow : _ ->
      pure
        ( Grid
            { tiles = rows,
              width = length firstRow,
              height = length rows
            }
        )
    [] -> parserFail "expected at least one row"
