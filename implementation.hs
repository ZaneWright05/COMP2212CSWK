import Data.List.Split (splitOn)
import Data.List (isPrefixOf, sort)
import Data.List.Split.Internals (build)

type CSV = IO ([[String]], Int)

data PRED = EQL String Int
          | NEQ String Int
          | AND PRED PRED
          | OR PRED PRED
          | NOT PRED
          | EQCOL Int Int
          | NEQCOL Int Int
        deriving (Show)

data PROJVAL = COL Int
             | CONST String
            --  | CONCAT PROJVAL PROJVAL
             | CONDITION PRED PROJVAL PROJVAL
        deriving (Show)


load :: String -> CSV
load path = do
        fileContent <- readFile path
        let fileList = map (map trim) (splitIntoLists (lines fileContent))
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

cartProd :: CSV -> CSV -> CSV
cartProd csv1 csv2 = do
        (a, aLen) <- csv1
        (b, bLen) <- csv2
        return (cartProd' a b, aLen + bLen)
    where
        cartProd' [] _ = []
        cartProd' ([""]:xs) ys = cartProd' xs ys -- skip empty rows
        cartProd' xs ([""]:ys) = cartProd' xs ys -- skip empty rows, doesnt work! :(
        cartProd' (x:xs) ys = map (x ++) ys ++ cartProd' xs ys

proj :: [PROJVAL] -> CSV -> CSV
proj cols csv = do -- need to check for arity ($x must be less than arity -1)
    (lines, _) <- csv
    let projection = map (proj' cols) lines
    return (projection, length cols)
    where
        proj' :: [PROJVAL] -> [String] -> [String]
        proj' [] _ = []
        proj' (x:xs) line = evaluateProjection x line : proj' xs line

evaluateProjection :: PROJVAL -> [String] -> String
evaluateProjection (COL x) line = line !! x
evaluateProjection (CONST x) _ = x
evaluateProjection (CONDITION pred x y) line = if evaluatePred pred line then evaluateProjection x line else evaluateProjection y line

select :: PRED -> CSV -> CSV
select pred csv = do
    (lines, a) <- csv
    let selected = filter (evaluatePred pred) lines
    return (selected, a)

-- take predicate, value in the row, return true or false
evaluatePred :: PRED -> [String] -> Bool
evaluatePred (EQL x pos) row = x == row !! pos
evaluatePred (NEQ x pos) row =  x /= row !! pos
evaluatePred (EQCOL x y) row = row !! x == row !! y
evaluatePred (NEQCOL x y) row = row !! x /= row !! y
evaluatePred (AND x y) z = evaluatePred x z && evaluatePred y z
evaluatePred (OR x y) z = evaluatePred x z || evaluatePred y z
evaluatePred (NOT x) y = not $ evaluatePred x y
-- evaluatePred (Col x) row = x < length row


-- join two csvs on the given columns (col1 from csv1, col2 from csv2)
join :: Int -> Int -> CSV -> CSV -> CSV
join col1 col2 csvA csvB = do
    (a, aLen) <- csvA
    (b, bLen) <- csvB
    prod <- cartProd csvA csvB
    select (EQCOL col1 (aLen + col2)) (return prod)


merge :: CSV -> CSV -> CSV
merge a b = do
    (csvA, aLen) <- a
    (csvB, bLen) <- b
    proj (COL 0: buildMerge' aLen bLen) (join 0 0 a b)

buildMerge' :: Int -> Int -> [PROJVAL]
buildMerge' a b = [CONDITION (EQL "" x) (COL (x + b)) (COL x) | x <- [1..a-1]]

intersect :: CSV -> CSV -> CSV
intersect a b = diff a (diff a b)

arityCheck :: Int -> Int -> Bool
arityCheck a b = a == b

sortCSV :: CSV -> IO [[String]]
sortCSV csv = do
    (lines, a) <- csv
    let sorted = sort lines
    return sorted

trim :: String -> String
trim = f . f
   where f = reverse . dropWhile (== ' ')