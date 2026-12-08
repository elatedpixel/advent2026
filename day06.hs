import Data.Foldable (foldl', minimumBy)
import Data.Map qualified as Map
import Data.Ord (comparing)
import Data.Set qualified as Set
import DataGraph (bfs)
import Text.Parsec
import Text.Parsec.String (Parser)

main :: IO ()
main = do
    input <- getContents
    case parse wires "stdin" input of
        Left err -> print err
        Right rows -> print (part1 (buildGraph rows))

type Light = Int

type Graph = Map.Map Light (Set.Set Light)

-- parse
wire :: Parser (Light, [Light])
wire = do
  light <- number
  _ <- char '-'
  linkedLists <- neighbors
  pure (light, linkedLists)

number :: Parser Light
number = read <$> many1 digit

neighbors :: Parser [Light]
neighbors = number `sepBy1` char ','

wires :: Parser [(Light, [Light])]
wires = sepEndBy1 wire newline

-- solve
buildGraph :: [(Light, [Light])] -> Graph
buildGraph rows = foldl' addRow Map.empty rows
  where
    addRow graph (light, neighbors) =
      foldl' (addBothWays light) graph neighbors

    addBothWays a graph b =
      addOneWay b a (addOneWay a b graph)

    addOneWay from to graph =
      Map.insertWith Set.union from (Set.singleton to) graph

part1 :: Graph -> Int
part1 graph =
  minimumBy (comparing (farthestDistance graph)) (Map.keys graph)
  where
    neighbors graph light =
      Set.toList (Map.findWithDefault Set.empty light graph)

    farthestDistance graph start =
      maximum (Map.elems (bfs (neighbors graph) start))
