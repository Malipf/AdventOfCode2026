import System.Environment (getArgs)
import Data.Set (fromList, toList)

data Button
  = Append Char
  | Mult Char
  | Div Char
  | Swap Char Char
  | Oct
  | Del
  | Empty

parseButton :: String -> Button
parseButton str =
  case init . tail $ str of
    [x] -> Append x
    '*':[x] -> Mult x
    '/':[x] -> Div x
    x:'-':'>':[y] -> Swap x y
    "oct" -> Oct
    "bksp" -> Del
    _ -> Empty

pressButton :: Button -> Int -> Int
pressButton (Append x) = read . append x . show
pressButton (Mult x) = (*) (read [x])
pressButton (Div x) = (flip div) (read [x])
pressButton (Swap x y) = read . swap x y . show
pressButton Oct = read . decToOct ""
pressButton Del = read . safeInit . show
pressButton Empty = id

append :: Char -> String -> String
append c str | str == "0" = [c] | otherwise = str ++ [c] 

safeInit :: String -> String
safeInit str = 
  case str of
    [x] -> "0"
    _ -> init str

swap :: Char -> Char -> String -> String
swap _ _ [] = []
swap c1 c2 (x:xs) = if x == c1 then c2 : swap c1 c2 xs else x : swap c1 c2 xs

decToOct :: String -> Int -> String
decToOct "" 0 = "0"
decToOct acc 0 = acc
decToOct acc dec = decToOct (show (rem dec 8) ++ acc) (div dec 8) 

allCombinations :: [Button] -> [(Button, Button, Button)]
allCombinations bs = [(x,y,z) | x <- bs, y <- bs, z <- bs]
 
applyCombinations :: [(Button, Button, Button)] -> [Int]
applyCombinations [] = []
applyCombinations ((b1, b2, b3):bs) = 
  (pressButton b3 . pressButton b2 . pressButton b1 $ 0) : applyCombinations bs

uq :: [Int] -> [Int]
uq = toList . fromList

allButtons :: Int -> [Button] -> [Int]
allButtons _ [] = []
allButtons n (x:xs) = pressButton x n : allButtons n xs 

applyOnce :: [Int] -> [Button] -> [Int]
applyOnce [] _ = []
applyOnce (x:xs) bs =  allButtons x bs ++ applyOnce xs bs

applyLots :: [Int] -> [Button] -> [Int]
applyLots numbers buttons = 
  if newNumbers == numbers 
    then numbers 
    else applyLots newNumbers buttons
  where
    newNumbers = uq . filter (<10000) . applyOnce numbers $ buttons

results :: String -> (Int, Int)
results input = (result1, result2)
  where
    result1 = sum . uq . applyCombinations . allCombinations
            . map parseButton . ("[ඞඞ]":) . words $ input
    result2 = sum . applyLots [0] . map parseButton . words $ input

main = do
  args <- getArgs
  case args of 
    [file] -> readFile file >>= print . results
    _ -> putStrLn "provide input file as argument"
