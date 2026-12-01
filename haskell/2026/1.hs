import qualified Data.Map as M
import Data.List
import Data.Ord

main = do
  input <- map (read :: String -> Integer) . lines <$> readFile "1.txt"
  let ids = map fst . sortBy (comparing snd) . M.assocs . M.fromListWith (+) $ (,1) <$> input
  mapM_ (print . product . take 3) [reverse ids, ids]

