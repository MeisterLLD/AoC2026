import Data.Array
import Data.Char (isLetter)
import qualified Data.HashMap.Strict as HM
import Data.Maybe (fromMaybe)


run :: [Char] -> Int
run prog =
  let
    n = length prog
    arr = listArray (0, n - 1) prog   -- accès O(1)
    cyc = "roygbv"
    loop ip dist
      | ip >= n                          = dist - 1
      | arr ! ip == cyc !! (dist `mod` 6) = loop (ip + 1) (dist + 1)
      | otherwise                        = loop ip (dist + 1)
  in loop 0 1

hmcounts :: [Char] -> HM.HashMap Char Int
hmcounts letters = HM.fromListWith (+) $ map (\c -> (c, 1)) letters

part2 :: [Char] -> Int
part2 program =
  let counts = hmcounts program
      nb ch = fromMaybe 0 (HM.lookup ch counts)
      newprog = concat [replicate (nb ch) ch | ch <- "rvbgyo"]
  in run newprog

main :: IO ()
main = do
  program <- filter isLetter <$> readFile "input2"
  putStrLn $ "Part 1: " ++ show (run program)
  putStrLn $ "Part 2: " ++ show (part2 program)
