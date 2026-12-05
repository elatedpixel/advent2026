import Data.List (nub)
import Text.Parsec

sample = unlines
    ["rgbrgbrgbr",
        "?rv",
        "o??v???y",
        "??bg?v??",
        "??b?????",
        "???"
    ]

main :: IO ()
main = do
    input <- getContents
    do
        print (part1 (lines input))
        print (part2 (lines input))

type Barcode = String

part1 :: [Barcode] -> Int
part1 barcodes =
    sum (map minInstructions barcodes)

minInstructions :: Barcode -> Int
minInstructions barcode = search 1
    where
    search k
        | canPrintWith k barcode = k
        | otherwise              = search (k + 1)

canPrintWith :: Int -> Barcode -> Bool
canPrintWith k barcode =
    all (\group -> length (nub group) <= 1) groups
    where
    groups =
        [ [ color
        | (i, color) <- zip [0..] barcode
        , i `mod` k == slot
        , color /= '?'
        ]
        | slot <- [0 .. k - 1]
        ]

part2 :: [Barcode] -> Int
part2 barcodes =
    minInstructions (concat barcodes)
