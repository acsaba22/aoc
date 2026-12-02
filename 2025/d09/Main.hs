module Main (main) where
import Data.List.Extra (split)

fname :: String
fname = "d09/input.txt"

type Point = (Int, Int)

toPoint :: [String] -> Point
toPoint [a, b] = (read a, read b)
toPoint _ = error "should be 2 nums"

pairsOf :: [a] -> [(a, a)]
pairsOf (x:xs) = map (x,) xs ++ pairsOf xs
pairsOf [] = []

rectSize :: (Point, Point) -> Int
rectSize ((x1, y1), (x2, y2)) = (abs (x2 - x1) + 1) * (abs (y2 - y1) + 1)

main :: IO ()
main = do
  input <- lines <$> readFile fname
  let points = map (toPoint . split (== ',')) $ input
  print points

  let p1 = foldl1 max $ map rectSize $ pairsOf points :: Int
  let p2 = 0 :: Int
  putStrLn $ "!!!!!!!!! P1: " ++ show p1
  putStrLn $ "!!!!!!!!! P2: " ++ show p2
