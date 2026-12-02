import Data.Char (isLetter)
import qualified Data.HashMap.Strict as HM
import Data.Maybe (fromMaybe)

run :: [Char] -> Int -> Int -> Int
run program ip dist
 | ip >= n                                 = dist - 1 
 | program !! ip == cyc !! (dist `mod` 6)  = run program (ip + 1) (dist + 1)
 | otherwise                               = run program ip (dist + 1)
 where 
  n = length program
  cyc = "roygbv"

hmcounts letters = HM.fromListWith (+) $ map (,1) letters 

part2 :: [Char] -> Int
part2 program = 
  let counts = hmcounts program 
      nb ch = fromMaybe 0 (HM.lookup ch counts) 
      newprog = concat [replicate (nb ch) ch | ch <- "rvbgyo"]
  in 
  run newprog 0 1 

main :: IO ()
main = do
  program <- filter isLetter <$> readFile "input2"
  putStrLn $ "Part 1: " ++ show (run program 0 1)
  putStrLn $ "Part 2: " ++ show (part2 program) 
