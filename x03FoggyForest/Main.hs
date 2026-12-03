import Data.List (iterate')
import Data.Vector (Vector)
import Data.Vector qualified as V

data Position = Tree | Ground
  deriving (Show, Eq)

isSquareLengthN :: V.Vector (V.Vector Position) -> Int -> Bool
isSquareLengthN forest n =
  let coordinatesToCheck = [(n, 0), (n, n), (0, n)]
   in all (\coordinate -> (forest V.! fst coordinate V.! snd coordinate) == Tree) coordinatesToCheck

findCountSquaresFromTopLeft :: V.Vector (V.Vector Position) -> Int
findCountSquaresFromTopLeft forest =
  case forest V.! 0 V.! 0 of
    Tree ->
      let containsSquare :: Int -> Int
          containsSquare n = if isSquareLengthN forest n then 1 else 0
          minLength = min (V.length forest) (V.length (forest V.! 1))
          isSquares = map containsSquare [1 .. minLength - 1]
       in sum isSquares
    Ground -> 0

findCountSquaresInSquare :: V.Vector (V.Vector Position) -> Int
findCountSquaresInSquare forest =
  case V.length forest of
    2 -> findCountSquaresFromTopLeft forest
    _ ->
      let truncatedMs = map (\i -> V.drop i forest) [1 .. (V.length forest) - 2]
          truncatedNs = map (\j -> V.map (V.drop j) forest) [1 .. (V.length forest) - 2]
          nextSquare = V.drop 1 (V.map (V.drop 1) forest)

          squaresAtCoordinate = findCountSquaresFromTopLeft forest
          squaresAlongColumn = (sum (map findCountSquaresFromTopLeft truncatedMs))
          squaresAlongRow = (sum (map findCountSquaresFromTopLeft truncatedNs))
       in squaresAtCoordinate + squaresAlongColumn + squaresAlongRow + findCountSquaresInSquare (nextSquare)

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let positions = map (\row -> map (\char -> if char == '#' then Tree else Ground) row) (lines contents)
  let forest = V.fromList (map V.fromList positions)
  print "Total Forests:"
  print (show (findCountSquaresInSquare forest))