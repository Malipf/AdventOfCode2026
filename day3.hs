import System.Environment

allCoordinates :: Int -> [String] -> [(Int, Int)]
allCoordinates _ [] = []
allCoordinates y (l:ls) = lineCoordinates l y 1 ++ allCoordinates (y+1) ls

lineCoordinates :: String -> Int -> Int -> [(Int, Int)]
lineCoordinates [] _ _ = []
lineCoordinates (c:cs) y x
  | c == '#' = (x,y) : lineCoordinates cs y (x+1)
  | otherwise = lineCoordinates cs y (x+1)

findSquares :: [(Int, Int)] -> Int
findSquares [] = 0
findSquares coordinates@((x,y):cs) =
  let
    rightCorners = findRightCorners coordinates
    bottomCorners = map (+(y-x)) rightCorners
    countSquares = length
                   . filter (\(a,b) -> elem (x,b) coordinates && elem (a,b) coordinates) 
                   . zip rightCorners $ bottomCorners
  in 
    countSquares + findSquares cs

findRightCorners :: [(Int, Int)] -> [Int]
findRightCorners ((_,y):cs) = map fst . takeWhile ((==y) . snd) . dropWhile ((/=y) . snd) $ cs

findOtherSquares :: [(Int, Int)] -> Int
findOtherSquares [] = 0 
findOtherSquares coordinates@((x,y):cs) = 
  let
    secondCorners = filter (\(a,b) -> x <= a && y <= b) cs
    maybeCorners = map (\(a,b) -> ((x+y-b,y-x+a),(a-b+y,a+b-x))) secondCorners
    filterImpossibles = filter (\((x1,y1),(x2,y2)) -> x1 > 0 || y1 > 0 || x1 > 0 || y2 > 0) maybeCorners
    validCorners = filter (\(a,b) -> elem a coordinates && elem b coordinates) filterImpossibles
  in
    length validCorners + findOtherSquares cs

results :: String -> (Int, Int)
results file = 
  let
    coordinates = allCoordinates 1 . lines $ file
    result1 = findSquares coordinates
    result2 = findOtherSquares coordinates
  in
    (result1, result2)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [file] -> readFile file >>= print . results
    _ -> putStrLn "provide input file as argument"
