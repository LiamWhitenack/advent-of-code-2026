import Data.List (iterate')
import Data.Vector (Vector)
import Data.Vector qualified as V
import Debug.Trace

data Position = Tree | Ground
  deriving (Show, Eq)

isUprightSquareLengthN :: V.Vector (V.Vector Position) -> Int -> Bool
isUprightSquareLengthN forest n =
  let coordinatesToCheck = [(n, 0), (n, n), (0, n)]
   in all (\coordinate -> (forest V.! fst coordinate V.! snd coordinate) == Tree) coordinatesToCheck

countUprightSquaresFromTopLeft :: V.Vector (V.Vector Position) -> Int
countUprightSquaresFromTopLeft forest =
  case forest V.! 0 V.! 0 of
    Tree ->
      let containsSquare :: Int -> Int
          containsSquare n = if isUprightSquareLengthN forest n then 1 else 0
          minLength = min (V.length forest) (V.length (forest V.! 1))
          isSquares = map containsSquare [1 .. minLength - 1]
       in sum isSquares
    Ground -> 0

countRotatedSquaresLengthN :: V.Vector (V.Vector Position) -> Int -> Int
countRotatedSquaresLengthN forest n =
  let squareCoordinatesToCheck = [(0, 0), (n, 0), (n, n), (0, n)]
      addTuples (a, b) (c, d) = (a + c, b + d)
      rotateCoordinates rotateN = zipWith (addTuples) [(rotateN, 0), (0, rotateN), (-rotateN, 0), (0, -rotateN)] squareCoordinatesToCheck
      isSquare coordinatesToCheck = all (\coordinate -> (forest V.! fst coordinate V.! snd coordinate) == Tree) coordinatesToCheck
      sumSquares isSquares = sum (map (\b -> if b then 1 else 0) isSquares)
   in sumSquares (map isSquare (map rotateCoordinates [0 .. n - 1]))

countRotatedSquaresFromTopLeft :: V.Vector (V.Vector Position) -> Int
countRotatedSquaresFromTopLeft forest =
  let countSquares :: Int -> Int
      countSquares n = countRotatedSquaresLengthN forest n
      minLength = min (V.length forest) (V.length (forest V.! 1))
      isSquares = map countSquares [1 .. minLength - 1]
   in sum isSquares

findCountSquaresInSquare ::
  V.Vector (V.Vector Position) ->
  (V.Vector (V.Vector Position) -> Int) ->
  Int
findCountSquaresInSquare forest countSquaresFromTopLeft =
  case V.length forest of
    2 -> countSquaresFromTopLeft forest
    _ ->
      let truncatedMs = map (\i -> V.drop i forest) [1 .. (V.length forest) - 2]
          truncatedNs = map (\j -> V.map (V.drop j) forest) [1 .. (V.length forest) - 2]
          nextSquare = V.drop 1 (V.map (V.drop 1) forest)

          squaresAtCoordinate = countSquaresFromTopLeft forest
          squaresAlongColumn = (sum (map countSquaresFromTopLeft truncatedMs))
          squaresAlongRow = (sum (map countSquaresFromTopLeft truncatedNs))
       in squaresAtCoordinate + squaresAlongColumn + squaresAlongRow + findCountSquaresInSquare (nextSquare) countSquaresFromTopLeft

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let positions = map (\row -> map (\char -> if char == '#' then Tree else Ground) row) (lines contents)
  let forest = V.fromList (map V.fromList positions)
  print "Total Upright Forests:"
  print (show (findCountSquaresInSquare forest countUprightSquaresFromTopLeft))
  print "Rotated Forests Along Edge:"
  print (show (countRotatedSquaresFromTopLeft forest))
  print "Total Rotated Forests:"
  print (show (findCountSquaresInSquare forest countRotatedSquaresFromTopLeft))