module DataGraph (bfs) where

import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Language.Haskell.TH.Syntax (Extension(UndecidableInstances))
import Data.Sequence (ViewL(..), (|>))

bfs :: Ord node => (node -> [node]) -> node -> Map.Map node Int
bfs adjacent start =
    go (Seq.singleton (start, 0)) (Map.singleton start 0)
    where
        go queue distances =
            case Seq.viewl queue of
                EmptyL -> distances

                (current, distance) :< rest ->
                    let (queue', distances') =
                            foldl'
                                (discover (distance + 1))
                                (rest, distances)
                                (adjacent current)
                    in go queue' distances'

        discover nextDistance (queue, distances) next
            | Map.member next distances =
                (queue, distances)
            | otherwise =
                (queue |> (next, nextDistance)
                    , Map.insert next nextDistance distances)
