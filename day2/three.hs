{-
Chock full of non-exhaustive pattern matching :(
-}

wpSeq :: String
wpSeq = "roygbv" ++ wpSeq

main :: IO ()
main = do
    s <- readFile "input2.txt"
    print . show $ solution s

solution :: String -> Int
solution inp = step wpSeq inp 0

step :: String -> String -> Int -> Int
step waypoints (c:cs) dist 
    | (null cs) = (dist+d)
    | otherwise = step remWpSeq cs (dist+d)
    where
        (remWpSeq, d) = wpDist waypoints c 0

wpDist :: String -> Char -> Int -> (String, Int)
wpDist waypoints@(wp:wps) c acc 
    | (acc == 0) && (wp == c) = (waypoints, 6)
    | (wp == c) = (waypoints, acc)
    | otherwise = wpDist wps c (acc+1)