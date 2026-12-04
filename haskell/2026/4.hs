import Data.Array
import Data.Maybe

solve target = head $ mapMaybe generate [1..]
  where barcode = listArray (1,n) target
        n = length target
        generate m = sequence [calc i m | i <- [1..m]]
        calc i m = consensus $ (barcode!) <$> [i, i+m .. n]

consensus = allEqual . filter (/='?')
  where allEqual [] = Just '?'
        allEqual (x:xs) = if all (==x) xs then Just x else Nothing

main = do
  targets <- lines <$> readFile "4.txt"
  print . sum $ map (length . solve) targets
  print . length . solve $ concat targets


