import QueryParser
import QueryLexer

import Test.HUnit

-- Define test cases with expected results
testCases :: [(String, Expr)]
testCases = [
    -- Test loading a CSV file
    ("LOAD('file.csv')", Load "file.csv"),
    
    -- Test union of two expressions
    ("UNION(LOAD('a.csv'))(LOAD('b.csv'))", Union (Load "a.csv") (Load "b.csv")),
    
    -- Test difference between two expressions
    ("DIFF(LOAD('a.csv'))(LOAD('b.csv'))", Diff (Load "a.csv") (Load "b.csv")),
    
    -- Test Cartesian product of two expressions
    ("CARTPROD(LOAD('a.csv'))(LOAD('b.csv'))", CartProd (Load "a.csv") (Load "b.csv")),
    
    -- Test projection with a list
    ("PROJ[1,2](LOAD('a.csv'))", Proj [Col 1, Col 2] (Load "a.csv")),
    
    -- Test selection with a predicate
    ("SELECT(EQL 'name' 1)(LOAD('a.csv'))", Select (Eql "name" 1) (Load "a.csv")),
    
    -- Test join operation
    ("JOIN 1,2,(LOAD('a.csv'))(LOAD('b.csv'))", Join 1 2 (Load "a.csv") (Load "b.csv")),
    
    -- Test merge operation
    ("MERGE(LOAD('a.csv'))(LOAD('b.csv'))", Merge (Load "a.csv") (Load "b.csv")),
    
    -- Test intersection of two expressions
    ("INTERSECT(LOAD('a.csv'))(LOAD('b.csv'))", Intersect (Load "a.csv") (Load "b.csv")),
    
    -- Test nested expressions
    ("UNION(SELECT(EQL 'name' 1)(LOAD('a.csv')))(DIFF(LOAD('b.csv'))(LOAD('c.csv')))", 
     Union (Select (Eql "name" 1) (Load "a.csv")) (Diff (Load "b.csv") (Load "c.csv")))
    -- Add more test cases as needed
    ]

-- Function to test the parser
testParser :: Test
testParser = TestList $ map (\(input, expected) -> TestCase (assertEqual input (parseExpr input) expected)) testCases

-- Run the tests
main :: IO ()
main = do
    runTestTT testParser
    return ()