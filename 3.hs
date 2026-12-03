import qualified Data.Set as Set

type Hashes = Set.Set (Int, Int)

parse :: [String] -> Hashes
parse ls = Set.fromList [ (i, j) | (i, l) <- zip [0..] ls, (j, c) <- zip [0..] l, c == '#' ]

part1 :: Hashes -> Int
part1 hs = length
  [ ()
  | (p, q) <- Set.toList hs
  , d <- [1 .. n]
  , all (`Set.member` hs) [(p+d, q), (p, q+d), (p+d, q+d)]
  ]
  where n = maximum . map fst $ Set.toList hs  

part2 :: Hashes -> Int
part2 hs = length
  [ ()
  | (p, q) <- Set.toList hs
  , a <- [1 .. n]
  , b <- [0 .. n]
  , all (`Set.member` hs) [(p+a, q+b), (p-b, q+a), (p+a-b, q+b+a)]
  ]
  where n = maximum . map fst $ Set.toList hs  

main :: IO ()
main = do
  grille <- parse . lines <$> readFile "input3"
  putStrLn $ "Part 1: " ++ show(part1 grille) 
  putStrLn $ "Part 2: " ++ show(part2 grille) 
