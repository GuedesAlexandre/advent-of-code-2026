import Data.List (sortBy)

count :: Int -> [Int] -> Int
count x ids = length (filter (\y -> y == x) ids)

unique :: [Int] -> [Int]
unique ids = foldr (\x acc -> if elem x acc then acc else x : acc) [] ids

frequencies :: [Int] -> [(Int, Int)]
frequencies ids = map (\x -> (x, count x ids)) (unique ids)

sortByCount :: [(Int, Int)] -> [(Int, Int)]
sortByCount pairs = sortBy (\(_, a) (_, b) -> compare b a) pairs

main :: IO ()
main = do
  content <- readFile "input.txt"
  let ids = map read (lines content)
  let top3 = take 3 (map fst (sortByCount (frequencies ids)))
  putStrLn ("Top 3 : " ++ show top3)
  putStrLn ("Partie 1 : " ++ show (product top3))
  let bottom3 = take 3 (map fst (reverse (sortByCount (frequencies ids))))
  putStrLn ("Bottom 3 : " ++ show bottom3)
  putStrLn ("Partie 2 : " ++ show (product bottom3))
