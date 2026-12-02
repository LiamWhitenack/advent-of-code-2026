import Data.List (maximumBy)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)

getCountOccurrences :: (Ord a) => [a] -> Map.Map a Int
getCountOccurrences xs = Map.fromListWith (+) [(x, 1) | x <- xs]

getKeyOfMaxValue :: (Ord a) => Map.Map a Int -> Maybe a
getKeyOfMaxValue counts =
  let compare max key frequency = (if frequency > snd max then (Just key, frequency) else max)
      kv = (Map.foldlWithKey compare (Nothing, 0) counts)
   in fst kv

getKeyOfMinValue :: (Ord a) => Map.Map a Int -> Maybe a
getKeyOfMinValue counts =
  let compare max key frequency = (if frequency < snd max then (Just key, frequency) else max)
      kv = (Map.foldlWithKey compare (Nothing, 999999999) counts)
   in fst kv

getNTimes :: (Ord a) => Map.Map a Int -> (Map.Map a Int -> Maybe a) -> Int -> [a]
getNTimes counts get n =
  case n of
    0 -> []
    _ -> case get counts of
      Just a -> a : getNTimes (Map.delete a counts) get (n - 1)
      Nothing -> []

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let numbers = map read (lines contents) :: [Int]
  let countOccurrences = getCountOccurrences numbers
  let max3Keys = getNTimes countOccurrences getKeyOfMaxValue 3
  let min3Keys = getNTimes countOccurrences getKeyOfMinValue 3

  print (product max3Keys)
  print (product min3Keys)