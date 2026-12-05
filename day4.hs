import System.Environment

calculateInstructions :: [String] -> Int
calculateInstructions [] = 0
calculateInstructions (x:xs) = calculateInstruction x "" 
                             + calculateInstructions xs

calculateInstruction :: String -> String -> Int
calculateInstruction [] _ = 1
calculateInstruction (x:xs) acc
  | isPart acc2 xs && replaceQ acc2 xs = length acc2
  | otherwise = calculateInstruction xs acc2
    where acc2 = acc ++ [x]

replaceQ :: String -> String -> Bool
replaceQ _ [] = True
replaceQ strQ barcode = 
  let
    size = length strQ
    maybeBarcode = cycle strQ
    replaced = zipWith (\x y -> if x == '?' then y else x) maybeBarcode barcode
    (n1,n2) = splitAt size replaced
  in
    if isPart n1 n2 then replaceQ n1 n2 else False
  

isSame :: Char -> Char -> Bool
isSame c1 c2 = c1 == c2 || c1 == '?' || c2 == '?'

isPart :: String -> String -> Bool
isPart [] _ = True
isPart str1 str2 = and . zipWith isSame str2 . cycle $ str1

results :: String -> (Int, Int)
results input = (result1, result2)
  where
    result1 = calculateInstructions . lines $ input
    result2 = (flip calculateInstruction) "" . concat . lines $ input

main :: IO ()
main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= print . results
    _ -> putStrLn "provide input file as argument" 
