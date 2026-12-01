import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing, Down(..))
import Data.List (sortBy)

main :: IO ()
main = do
    input <- getContents
    case parse (ids <* spaces <* eof) "stdin" input of
        Left err -> print err
        Right parsed -> do
            print (part1 parsed)
            print (part2 parsed)

type ID = Integer

-- parse
digits :: Parser String
digits = many1 digit

number :: Parser ID
number = read <$> digits

ids :: Parser [ID]
ids = sepEndBy1 number $ char '\n'

-- solve

-- part 1
part1 :: [ID] -> Integer
part1 ids = 
    let sortedPairs = sortBy (comparing (Down . snd)) (Map.toList (frequencies ids))
    in product (map fst (take 3 sortedPairs))

frequencies :: [ID] -> Map.Map ID Int
frequencies ids = Map.fromListWith (+) [(n,1) | n <- ids]

-- part 2
part2 :: [ID] -> Integer
part2 ids = 
    product . map fst . take 3 $ sortBy (comparing snd) (Map.toList (frequencies ids))