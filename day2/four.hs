{-
Chock full of non-exhaustive pattern matching :(
AND non-wp chars not checked :(
Under the assumption beginning from red waypoint.
-}

import Data.List (elemIndex, sort)
import Data.Ord (comparing)
import Data.Maybe (fromMaybe)

newtype Waypoint = Waypoint Char
    deriving (Show, Eq)

instance Ord Waypoint where
    compare :: Waypoint -> Waypoint -> Ordering
    compare = comparing (\(Waypoint c) -> fromMaybe (length wpOrd) $ elemIndex c wpOrd)
        where
            wpOrd :: String
            wpOrd = "rvbgyo"


toWaypoint :: Char -> Waypoint
toWaypoint c = (Waypoint c)

fromWaypoint :: Waypoint -> Char
fromWaypoint (Waypoint c) = c

wpOrderString :: String -> String
wpOrderString = map fromWaypoint . sort . map toWaypoint

wpSeq :: String
wpSeq = "roygbv" ++ wpSeq

main :: IO ()
main = do
    s <- readFile "input2.txt"
    print . show $ solution s

solution :: String -> Int
solution inp = step wpSeq (wpOrderString inp) 0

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