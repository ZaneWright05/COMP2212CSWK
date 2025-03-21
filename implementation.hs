import Data.List.Split (splitOn)
import Data.List (isPrefixOf)

type CSV = IO ([[String]], Int)

data PRED = EQ String
          | NEQ String
          | AND PRED PRED
          | OR PRED PRED
          | NOT PRED
        deriving (Show)

load :: String -> CSV
load path = do
        fileContent <- readFile path
        let fileList = splitIntoLists (lines fileContent)
        return (fileList, length $ head fileList)

splitIntoLists :: [String] -> [[String]]
splitIntoLists [] = []
splitIntoLists (x:xs) =
    let z = splitOn "," x:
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

cartProd :: CSV -> CSV -> CSV
cartProd csv1 csv2 = do
        (a, aLen) <- csv1
        (b, bLen) <- csv2
        return (cartProd' a b, aLen + bLen)
    where
        cartProd' [] _ = []
        cartProd' ([""]:xs) ys = cartProd' xs ys -- skip empty rows
        cartProd' xs ([""]:ys) = cartProd' xs ys -- skip empty rows, doesnt work! :()
        cartProd' (x:xs) ys = map (x ++) ys ++ cartProd' xs ys

proj :: [String] -> CSV -> CSV
proj cols csv = do
    (lines, _) <- csv
    let projection = map (proj' cols) lines
    return (projection, length $ head projection)
    where
        proj' :: [String] -> [String] -> [String]
        proj' [] _ = []
        proj' (c:cs) line
            | "$" `isPrefixOf` c = (line !! (read (drop 1 c) :: Int)) : proj' cs line
            | otherwise = c : proj' cs line

arityCheck :: Int -> Int -> Bool
arityCheck a b = a == b