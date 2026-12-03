{-
Not terribly efficient: a set would be better.
-}

import Data.List (delete)
import Distribution.Compat.Lens (_1)

main :: IO ()
main = do
    s <- readFile "input3.txt"
    print . show $ solution s

solution :: String -> Int
solution = getSquares . trees

trees :: String -> [ (Int, Int) ]
trees inp = parse inp 0 0
    where
        parse :: String -> Int -> Int -> [ (Int, Int) ]
        parse [] _ _ = []
        parse (c:cs) row col
            | c == '.' = parse cs row (col+1)
            | c == '#' = (row, col) : parse cs row (col+1)
            | c == '\n' = parse cs (row+1) 0

{-
r1 /= r2 = 0 to avoid counting parallelograms && redundant checking.
-}
getSquares :: [ (Int, Int) ] -> Int
getSquares [] = 0
getSquares vs = squares (head vs) (tail vs) + getSquares (tail vs)
    where
        squares :: (Int, Int) -> [ (Int, Int) ] -> Int
        squares _ [] = 0 
        squares v1@(r1, c1) vertices@(v2@(r2, c2):vs)
            | r1 /= r2 = 0
            | (r1+dc, c1) `elem` vertices && (r2+dc, c2) `elem` vertices 
                = 1 + squares v1 (delete v2 $ vertices)
            | otherwise = squares v1 vs
            where
                dc = c2-c1
