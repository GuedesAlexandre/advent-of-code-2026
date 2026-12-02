import Data.List (delete, maximumBy)
import Data.Ord (comparing)

position :: Char -> Either String Int
position 'r' = Right 0
position 'o' = Right 1
position 'y' = Right 2
position 'g' = Right 3
position 'b' = Right 4
position 'v' = Right 5
position _ = Left "couleur inconnue"

colors :: String -> Either String [Int]
colors = traverse position

distance :: Int -> Int -> Int
distance from to = if d == 0 then 6 else d
  where d = mod (to - from) 6

part1 :: Int -> [Int] -> Int
part1 _ [] = 0
part1 from (next : rest) = distance from next + part1 next rest

part2 :: Int -> [Int] -> Int
part2 _ [] = 0
part2 from remaining = distance from next + part2 next (delete next remaining)
  where next = maximumBy (comparing (distance from)) remaining

main :: IO ()
main = do
  content <- readFile "input.txt"
  case colors (filter (`elem` "roygbv") content) of
    Left errorMessage -> putStrLn errorMessage
    Right program -> do
      putStrLn ("Partie 1 : " ++ show (part1 0 program))
      putStrLn ("Partie 2 : " ++ show (part2 0 program))
