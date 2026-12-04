import qualified Data.Set as Set


areCompatible bc k r = 
  let n   = length bc 
      ens = Set.fromList [bc !! i | i <- [0..n-1], i `mod` k == r, bc !! i /= '?'] 
  in 
  Set.size ens <= 1 

doable k bc = 
  all (areCompatible bc k) [0 .. k-1]

cost bc = 
  let go k bc = if doable k bc then k else go (k+1) bc
  in go 1 bc


part1 bcs = sum $ map cost bcs


main :: IO ()
main = do
  barcodes <- lines <$> readFile "input4"
  print $ part1 barcodes
  barcode <- filter (/= '\n') <$>readFile "input4" 
  print $ part1 [barcode]
