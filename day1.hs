import System.Environment
import Data.List
import Data.Ord

parseInput :: String -> [Int]
parseInput = map read . lines

countConsequents :: [Int] -> [(Int, Int)]
countConsequents [] = []
countConsequents (x:xs) = (x, occurrence x xs)  : (countConsequents . deleteDublicates x $ xs)

occurrence :: Int -> [Int] -> Int
occurrence n [] = 0
occurrence n (x:xs) = if n == x then occurrence n xs + 1 else occurrence n xs

deleteDublicates :: Int -> [Int] -> [Int]
deleteDublicates n [] = []
deleteDublicates n (x:xs) = if n == x then deleteDublicates n xs else x : deleteDublicates n xs

results :: String -> (Int, Int)
results input = (calculate . reverse $ input2, calculate input2)
  where input2 = map fst .sortBy (comparing snd) . countConsequents . parseInput $ input
        calculate = foldl1' (*) . take 3

main :: IO ()
main = do 
  args <- getArgs
  case args of
    [file] -> do
      content <- readFile file
      print . results $ content
    _ -> putStrLn "provide input file as argument"
