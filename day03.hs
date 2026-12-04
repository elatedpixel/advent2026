import Data.Set qualified as Set

main :: IO ()
main = do
  input <- getContents
  let grid = parseGrid (lines input)
   in do
        print (part1 grid)
        print (part2 grid)

data Grid = Grid
  { width :: Int,
    height :: Int,
    trees :: Set.Set (Int, Int)
  }

parseGrid :: [String] -> Grid
parseGrid rows@(firstRow : _) =
  Grid
    { width = length firstRow,
      height = length rows,
      trees =
        Set.fromList
          [ (r, c)
          | (r, row) <- zip [0 ..] rows,
            (c, ch) <- zip [0 ..] row,
            ch == '#'
          ]
    }

isSquare :: Grid -> (Int, Int) -> (Int, Int) -> Bool
isSquare grid (r, c) (dr, dc) =
  let corners =
        [ (r, c),
          (r + dr, c + dc),
          (r - dc, c + dr),
          (r + dr - dc, c + dc + dr)
        ]
   in all (`Set.member` trees grid) corners

part1 :: Grid -> Int
part1 grid@(Grid {width, height}) =
  length
    [ ()
    | r <- [0 .. height - 1],
      c <- [0 .. width - 1],
      s <- [1 .. min (height - 1 - r) (width - 1 - c)],
      isSquare grid (r, c) (s, 0)
    ]

part2 :: Grid -> Int
part2 grid =
  let positions = Set.toList (trees grid)
      matches =
        length
          [ ()
          | (r, c) <- positions,
            (r2, c2) <- positions,
            (r, c) /= (r2, c2),
            let dr = r2 - r,
            let dc = c2 - c,
            isSquare grid (r, c) (dr, dc)
          ]
   in matches `div` 4