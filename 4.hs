import qualified Data.IntMap.Strict as IntMap

doable :: IntMap.Key -> String -> Bool
doable k bc = go known IntMap.empty
  where
    known = [(i, c) | (i, c) <- zip [0..] bc, c /= '?']
    go [] _ = True
    go ((i, c):xs) acc =
      let r = i `mod` k
      in case IntMap.lookup r acc of
           Nothing -> go xs (IntMap.insert r c acc)
           Just c0 -> c0 == c && go xs acc

cost :: String -> IntMap.Key
cost bc = 
  let go k = if doable k bc then k else go (k+1) 
  in go 1 

part1 :: [String] -> IntMap.Key
part1 bcs = sum $ map cost bcs

main :: IO ()
main = do
  barcodes <- lines <$> readFile "input4"
  print $ part1 barcodes
  barcode <- filter (/= '\n') <$> readFile "input4" 
  print $ part1 [barcode]

