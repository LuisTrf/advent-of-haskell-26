import Data.Maybe (fromMaybe)
import Data.List (stripPrefix, (!?))

main :: IO ()
main = do
    s <- readFile "input.txt"
    print $ solution s

solution :: String -> String
solution inp = build (pstart, plength) seed 1
    where
        (seed, pstart, plength) = parse inp

parse :: String -> (String, Int, Int)
parse inp = (seed, pstart, plength)
    where
        lns = lines inp 
        seed = fromMaybe "" (stripPrefix "Seed: " (fromMaybe "" (lns !? 0)))
        pstart = read $ fromMaybe "0" (stripPrefix "Password start: " (fromMaybe "" (lns !? 1))) 
        plength = read $ fromMaybe "0" (stripPrefix "Password length: " (fromMaybe "" (lns !? 2))) 

build :: (Int, Int) -> String -> Int -> String
build inp@(pstart, plength) str acc
    | (length str < pstart+plength) = build inp (str ++ (reverse $ take acc $ drop (acc-1) str)) (acc+1)
    | otherwise = take plength $ drop (pstart-1) str