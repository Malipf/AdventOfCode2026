import System.Environment
import Data.List

waypoints :: String
waypoints = cycle "oygbvr"

add1ToFirst :: (Int, String) -> (Int, String)
add1ToFirst (x, y) = (x + 1, y)

distanceToWaypoint :: Char -> String -> (Int, String)
distanceToWaypoint i (w:ws) 
  | i == w = (1, ws)
  | otherwise = add1ToFirst (distanceToWaypoint i ws)

totalTravel :: String -> String -> Int
totalTravel [] _ = 0
totalTravel (i:is) w = 
  let 
    (c, w2) = distanceToWaypoint i w 
  in 
    totalTravel is w2 + c

convert :: Char -> Int
convert c = case c of 
  'r' -> 1
  'v' -> 2
  'b' -> 3
  'g' -> 4
  'y' -> 5
  'o' -> 6

results :: String -> (Int, Int)
results input = 
  let
    result1 = totalTravel input waypoints
    result2 = totalTravel (sortOn convert input) waypoints
  in 
    (result1, result2)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= print . results . init
    _ -> putStrLn "provide input file as argument" 
