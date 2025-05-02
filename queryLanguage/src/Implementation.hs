module Implementation where

import Data.List.Split (splitOn)
import Data.List (isPrefixOf, sort, intercalate)
import Data.List.Split.Internals (build)
import Debug.Trace (trace, traceIO)
import Data.Maybe (isNothing, fromJust)
import Control.Exception

data ProjectionError = ProjectionError String
     deriving (Show)
instance Exception ProjectionError
    where
        displayException (ProjectionError msg) = msg

type CSV = ([[String]], Int)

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
             | CONDITION PRED PROJVAL PROJVAL
        deriving (Show)


load :: String -> IO CSV
load path = do
        fileContent <- readFile path
        let fileList = filterEmpty ( map (map trim) (splitIntoLists (lines fileContent)))
        return (fileList, length $ head fileList)

filterEmpty :: [[String]] -> [[String]]
filterEmpty [] = []
filterEmpty (x:xs) | x == [""] = filterEmpty xs
                    | otherwise = x : filterEmpty xs

splitIntoLists :: [String] -> [[String]]
splitIntoLists [] = []
splitIntoLists (x:xs) =
    let z = splitOn "," x
        zs = splitIntoLists xs
    in z : zs

union :: CSV -> CSV -> CSV
union (a, aLen) (b, bLen) | arityCheck aLen bLen = (a ++ b, aLen)
                          | otherwise = error "The number of columns in the two CSVs are not equal"

diff :: CSV -> CSV -> CSV
diff (a, aLen) (b, bLen) | arityCheck aLen bLen =  (a `diff'` b, aLen)
                         | otherwise = error "The number of columns in the two CSVs are not equal"
    where
        diff' :: [[String]] -> [[String]] -> [[String]]
        diff' [] _ = []
        diff' (x:xs) ys | x `elem` ys = diff' xs ys
                        | otherwise = x : diff' xs ys

cartProd :: CSV -> CSV -> CSV
cartProd (a, aLen)  (b, bLen) = (cartProd' a b, aLen + bLen)
    where
        cartProd' [] _ = []
        cartProd' (x:xs) ys = trace ("x: " ++ show x ++ ", ys: " ++ show ys) $
            map (x ++) ys ++ cartProd' xs ys

proj :: [PROJVAL] -> CSV -> CSV
proj cols (lines, len) | isNothing checkedCols = (map (proj' cols) lines, length cols)-- need to check for arity ($x must be less than arity -1)
                       | otherwise =
                        throw (ProjectionError ("Column(s) " ++ intercalate ", " (map show (fromJust checkedCols)) ++ " out of bounds for csv size " ++ show len))
    where
        checkedCols = checkPROJVAL cols len []
        proj' :: [PROJVAL] -> [String] -> [String]
        proj' [] _ = []
        proj' (x:xs) line = evaluateProjection x line : proj' xs line

checkPROJVAL :: [PROJVAL] -> Int -> [Int] -> Maybe [Int]
checkPROJVAL [] _ acc | null acc          = Nothing
                      | otherwise         = Just acc
checkPROJVAL (COL x : xs) a acc | x > a || x < -1 = checkPROJVAL xs a (x:acc)
                                | otherwise = checkPROJVAL xs a acc
checkPROJVAL (CONST _ : xs) a acc         = checkPROJVAL xs a acc
checkPROJVAL (CONDITION _ x y : xs) a acc = checkPROJVAL (x:y:xs) a acc

evaluateProjection :: PROJVAL -> [String] -> String
evaluateProjection (COL x) line = line !! x
evaluateProjection (CONST x) _ = x
evaluateProjection (CONDITION pred x y) line = if evaluatePred pred line then evaluateProjection x line else evaluateProjection y line

select :: PRED -> CSV -> CSV
select pred (lines, a) = (selected, a)
    where
        selected = filter (evaluatePred pred) lines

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
join col1 col2 csvA@(a, aLen) csvB@(b, bLen) = select (EQCOL col1 (aLen + col2)) prod
    where
        prod = cartProd csvA csvB


merge :: CSV -> CSV -> CSV
merge  a@(_, aLen)  b@(_, bLen)  = proj (COL 0: buildMerge' aLen bLen) (join 0 0 a b)

buildMerge' :: Int -> Int -> [PROJVAL]
buildMerge' a b = [CONDITION (EQL "" x) (COL (x + b)) (COL x) | x <- [1..a-1]]

intersect :: CSV -> CSV -> CSV
intersect a b = diff a (diff a b)

arityCheck :: Int -> Int -> Bool
arityCheck a b = a == b

sortCSV :: CSV -> [[String]]
sortCSV (lines, _)  = sort lines

trim :: String -> String
trim = f . f
   where f = reverse . dropWhile (== ' ')