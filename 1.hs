import qualified Data.HashMap.Strict as HM
import Data.List (sortBy)
import Data.Ord (comparing)

hmcounts numbers = HM.fromListWith (+) $ map (,1) numbers 

solve numbers key = product (take 3 k) where 
  dico = hmcounts numbers 
  triee = sortBy (comparing key) $ HM.toList dico 
  k = map (read . fst) triee

main :: IO ()
main = do
  lignes <- lines <$> readFile "input1"
  putStrLn $ "Part 1: " ++ show (solve lignes snd)
  putStrLn $ "Part 2: " ++ show (solve lignes (\x -> -snd x))


