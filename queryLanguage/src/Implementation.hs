module Implementation (
    CSV
  , PRED(..)
  , PROJVAL(..)
  , RunTimeError(..)
  , load
  , union
  , diff
  , cartProd
  , proj
  , select
  , join
  , merge
  , intersect
  , sortCSV
  , trim
)
where 

import Data.List.Split (splitOn)
import Data.List (sort, intercalate)
import Data.Maybe (isNothing, fromJust)
import Control.Exception

data RunTimeError = ProjectionError String
    | InputError String
    | SelectionError String
    | JoinError String
    | UntrackedError String
    | DiffError String
    | UnionError String
    | IntersectError String
    deriving (Show)

instance Exception RunTimeError
    where
        displayException (InputError msg) = msg
        displayException (ProjectionError msg) = msg
        displayException (SelectionError msg) = msg
        displayException (JoinError msg) = msg
        displayException (UntrackedError msg) = msg
        displayException (DiffError msg) = msg
        displayException (UnionError msg) = msg
        displayException (IntersectError msg) = msg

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
        fileContent <- safeReadFile path 
        case fileContent of
            Left _ -> throw (InputError ("Error reading file: " ++ path))
            Right content -> do
                let fileList =  map (map trim) (splitIntoLists (lines content))
                case safeHead fileList of
                    Nothing -> throw (InputError ("Empty CSV file: " ++ path))
                    Just line -> do 
                        let arity = length line
                        if arity == 0 then throw (InputError ("Empty CSV file: " ++ path))
                        else do
                            let checkedArity = ensureArity fileList arity 1
                            case checkedArity of
                                Nothing -> return (fileList, arity)
                                Just pos -> throw (InputError ("CSV file \""++ path ++"\" has inconsistent number of columns. Issue at line: " ++ show pos))

safeReadFile :: FilePath -> IO (Either IOException String)
safeReadFile path = try (readFile path)

splitIntoLists :: [String] -> [[String]]
splitIntoLists [] = []
splitIntoLists (x:xs) =
    let z = splitOn "," x
        zs = splitIntoLists xs
    in z : zs

ensureArity :: [[String]] -> Int -> Int -> Maybe Int
ensureArity [] _ _ = Nothing
ensureArity (x:xs) a pos | a == length x = ensureArity xs a (pos + 1)
                         | otherwise = Just pos

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x:_) = Just x

union :: CSV -> CSV -> CSV
union (a, aLen) (b, bLen) | arityCheck aLen bLen = (a ++ b, aLen)
                          | otherwise = throw (UnionError "The number of columns in the two CSVs are not equal")

diff :: CSV -> CSV -> CSV
diff (a, aLen) (b, bLen) | arityCheck aLen bLen =  (a `diff'` b, aLen)
                         | otherwise = throw (DiffError "The number of columns in the two CSVs are not equal")
    where
        diff' :: [[String]] -> [[String]] -> [[String]]
        diff' [] _ = []
        diff' (x:xs) ys | x `elem` ys = diff' xs ys
                        | otherwise = x : diff' xs ys

cartProd :: CSV -> CSV -> CSV
cartProd (a, aLen)  (b, bLen) = (cartProd' a b, aLen + bLen)
    where
        cartProd' [] _ = []
        cartProd' ([""]:xs) ys = cartProd' xs ys
        cartProd' xs ([""]:ys) = cartProd' xs ys
        cartProd' (x:xs) ys = map (x ++) ys ++ cartProd' xs ys

proj :: [PROJVAL] -> CSV -> CSV
proj cols (file, len) | isNothing checkedCols = (map (proj' cols) file, length cols)
                       | otherwise =
                        throw (ProjectionError ("Column(s) " ++ intercalate ", " (map show (fromJust checkedCols)) ++ " out of bounds for csv arity " ++ show len))
    where
        checkedCols = checkPROJVAL cols len []
        proj' :: [PROJVAL] -> [String] -> [String]
        proj' [] _ = []
        proj' (x:xs) line = evaluateProjection x line : proj' xs line

checkPROJVAL :: [PROJVAL] -> Int -> [Int] -> Maybe [Int]
checkPROJVAL [] _ acc | null acc          = Nothing
                      | otherwise         = Just acc
checkPROJVAL (COL x : xs) a acc | x >= a || x < 0 = checkPROJVAL xs a (x:acc)
                                | otherwise = checkPROJVAL xs a acc
checkPROJVAL (CONST _ : xs) a acc         = checkPROJVAL xs a acc
checkPROJVAL (CONDITION cond x y : xs) a acc | isNothing condCheck = checkPROJVAL (x:y:xs) a acc
                                             | otherwise = throw (ProjectionError ("Conditional predicate contains out of bound column(s) " ++ intercalate ", " (map show (fromJust condCheck)) ++ " for csv arity " ++ show a))
    where
        condCheck = checkPred (buildPredIntList cond) a []

evaluateProjection :: PROJVAL -> [String] -> String
evaluateProjection (COL x) line = line !! x
evaluateProjection (CONST x) _ = x
evaluateProjection (CONDITION predicate x y) line = if evaluatePred predicate line then evaluateProjection x line else evaluateProjection y line

select :: PRED -> CSV -> CSV
-- need to check if the predicate is valid for the csv
select predicate (file, a) | isNothing checkedPred = (selected, a)
                       | otherwise = throw (SelectionError ("Column(s) " ++ intercalate ", " (map show (fromJust checkedPred)) ++ " out of bounds for csv arity " ++ show a))
    where
        selected = filter (evaluatePred predicate) file
        checkedPred = checkPred (buildPredIntList predicate) a []

-- take predicate, value in the row, return true or false
evaluatePred :: PRED -> [String] -> Bool
evaluatePred (EQL x pos) row = x == row !! pos
evaluatePred (NEQ x pos) row =  x /= row !! pos
evaluatePred (EQCOL x y) row = row !! x == row !! y
evaluatePred (NEQCOL x y) row = row !! x /= row !! y
evaluatePred (AND x y) z = evaluatePred x z && evaluatePred y z
evaluatePred (OR x y) z = evaluatePred x z || evaluatePred y z
evaluatePred (NOT x) y = not $ evaluatePred x y

-- check if the predicate is valid for the csv
checkPred :: [Int] -> Int -> [Int] -> Maybe [Int]
checkPred [] _ [] = Nothing
checkPred [] _ ys = Just ys
checkPred (x:xs) a ys | x >= a = checkPred xs a (ys ++ [x])
                      | otherwise = checkPred xs a ys

-- extract the columns from the predicate
buildPredIntList :: PRED -> [Int]
buildPredIntList (EQL _ pos) = [pos]
buildPredIntList (NEQ _ pos) = [pos]
buildPredIntList (EQCOL x y) = [x, y]
buildPredIntList (NEQCOL x y) = [x, y]
buildPredIntList (AND x y) = buildPredIntList x ++ buildPredIntList y
buildPredIntList (OR x y) = buildPredIntList x ++ buildPredIntList y
buildPredIntList (NOT x) = buildPredIntList x


-- join two csvs on the given columns (col1 from csv1, col2 from csv2)
join :: Int -> Int -> CSV -> CSV -> CSV
join col1 col2 csvA@(_, aLen) csvB@(_, bLen) | col1 < aLen && col2 < bLen = select (EQCOL col1 (aLen + col2)) prod
                                             | col1 >= aLen = throw (JoinError ("Column " ++ show col1 ++ " out of bounds for first CSV with arity " ++ show aLen))
                                             | col2 >= bLen = throw (JoinError ("Column " ++ show col2 ++ " out of bounds for second CSV with arity " ++ show bLen))
                                             | otherwise = throw (JoinError ("Column " ++ show col1 ++ " out of bounds for first CSV with arity " ++ show aLen ++ " or column " ++ show col2 ++ " out of bounds for second CSV with arity " ++ show bLen))
    where
        prod = cartProd csvA csvB


merge :: CSV -> CSV -> CSV
merge  a@(_, aLen)  b@(_, bLen)  = proj (COL 0: buildMerge' aLen bLen) (join 0 0 a b) -- no merge errors needed, CSV must be at leat 1 column

buildMerge' :: Int -> Int -> [PROJVAL]
buildMerge' a _ = [CONDITION (EQL "" x) (COL (x + a)) (COL x) | x <- [1..a-1]]

intersect :: CSV -> CSV -> CSV
intersect a@(_,aLen) b@(_,bLen) | arityCheck aLen bLen = diff a (diff a b)
                          | otherwise = throw (IntersectError ("Column " ++ show aLen ++ " out of bounds for first CSV with arity " ++ show aLen))

arityCheck :: Int -> Int -> Bool
arityCheck a b = a == b

sortCSV :: CSV -> [[String]]
sortCSV (file, _)  = sort file

trim :: String -> String
trim = f . f
   where f = reverse . dropWhile (== ' ')