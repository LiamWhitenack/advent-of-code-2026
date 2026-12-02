import Data.List (maximumBy, sortBy)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)

getPositionOfColor :: Char -> Int
getPositionOfColor char =
  case char of
    'o' -> 1
    'y' -> 2
    'g' -> 3
    'b' -> 4
    'v' -> 5
    'r' -> 6

getDistanceBetweenPositions :: Int -> Int -> Int
getDistanceBetweenPositions currentPosition nextPosition = nextPosition - currentPosition + if nextPosition <= currentPosition then 6 else 0

getTotalDistance :: Int -> [Int] -> Int
getTotalDistance currentPosition positions =
  case positions of
    [] -> 0
    _ ->
      let next : rest = positions
          traveled = getDistanceBetweenPositions currentPosition next
       in traveled + getTotalDistance next rest

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let positions = map getPositionOfColor contents
  let descendingPositions = sortBy (\a b -> compare b a) positions
  print "Total Current Distance:"
  print (getTotalDistance 6 positions)
  print "Optimized Input for Distance:"
  print (getTotalDistance 6 descendingPositions)