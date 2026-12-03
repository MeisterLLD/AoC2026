import qualified Data.HashSet as HS

type Hashes = HS.HashSet (Int, Int)

parse :: [String] -> Hashes
parse ls = HS.fromList
  [ (i, j) | (i, l) <- zip [0 ..] ls, (j, c) <- zip [0 ..] l, c == '#' ]

gridSize :: [(Int, Int)] -> Int
gridSize pts = maximum [max i j | (i, j) <- pts]

part1 :: Hashes -> Int
part1 hs = length
  [ ()
  | (p, q) <- pts
  , d <- [1 .. n - max p q]
  , all (`HS.member` hs) [(p + d, q), (p, q + d), (p + d, q + d)]
  ]
  where
    pts = HS.toList hs
    n   = gridSize pts

part2 :: Hashes -> Int
part2 hs = length
  [ ()
  | (p, q) <- pts
  , a <- [1 .. n - p]
  , b <- [0 .. min p (n - q - a)]
  , all (`HS.member` hs) [(p + a, q + b), (p + a - b, q + a + b), (p - b, q + a)]
  ]
  where
    pts = HS.toList hs
    n   = gridSize pts

main :: IO ()
main = do
  grille <- parse . lines <$> readFile "input3"
  putStrLn $ "Part 1: " ++ show (part1 grille)
  putStrLn $ "Part 2: " ++ show (part2 grille)
