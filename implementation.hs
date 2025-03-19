import Data.List.Split (splitOn)

type CSV = IO ([[String]], Int)

data PRED = EQ String
          | NEQ String
          | AND PRED PRED
          | OR PRED PRED
          | NOT PRED
        deriving (Show)

load :: String -> CSV
load file = do
        fileContent <- readFile file
        let fileList = splitIntoLists (lines fileContent)
        return (fileList, length $ head fileList)

splitIntoLists :: [String] -> [[String]]
splitIntoLists [] = []
splitIntoLists (x:xs) =
    let z = splitOn "," x
        zs = splitIntoLists xs
    in z : zs

union :: CSV -> CSV -> CSV
union csv1 csv2 = do
    (a, aLen) <- csv1
    (b, bLen) <- csv2
    if arityCheck aLen bLen then
        return (a ++ b, aLen)
    else
        error "The number of columns in the two CSVs are not equal"

diff :: CSV -> CSV -> CSV
diff csv1 csv2 = do
    (a, aLen) <- csv1
    (b, bLen) <- csv2
    if arityCheck aLen bLen then
        return (a `diff'` b, aLen)
    else
        error "The number of columns in the two CSVs are not equal"
    where
        diff' :: [[String]] -> [[String]] -> [[String]]
        diff' [] _ = []
        diff' (x:xs) ys | x `elem` ys = diff' xs ys
                        | otherwise = x : diff' xs ys

arityCheck :: Int -> Int -> Bool
arityCheck a b = a == b              