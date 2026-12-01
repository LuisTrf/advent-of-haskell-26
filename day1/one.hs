import Data.List (group, sort, sortBy)
import Data.Ord (comparing)
import Data.Function (on)

main :: IO ()
main = do
    s <- readFile "input1.txt" 
    print . show $ solution s

solution :: String -> Int
solution = product . map fst . getCommonestThree

getCommonestThree :: String -> [(Int, Int)]
getCommonestThree xs = take 3 $ sortBy (flip compare `on` snd) (zipCount xs)

zipCount :: String -> [(Int, Int)]
zipCount = map (\xs -> (head xs, length xs)) . group . sort . map read . lines