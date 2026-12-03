import Control.Monad
import Data.List
import qualified Data.Map as M
import Data.Maybe
import Test.QuickCheck

part1 program = sum $ loop program (cycle "roygbv")
  where loop [] _ = []
        loop (x:xs) waypoints =
            let (w1,w2) = break (==x) (tail waypoints)
            in (1 + length w1 : loop xs w2)

part2 program =
    let counts = M.fromListWith (+) ((,1) <$> program)
        orderings = permutations "roygbv"
        f ordering = concatMap (\c -> replicate (M.findWithDefault 0 c counts) c) ordering
        programs = map f orderings
    in maximum (map part1 programs)

part1fast program =
  let numbers = map (\c -> fromJust (c `elemIndex` "roygbv")) program
      numbers0 = 0 : numbers
      pairs = zip numbers0 (tail numbers0)
      distances = map (\(a,b) -> ((b-a)-1) `mod` 6 + 1) pairs
  in sum distances

part2fast program =
  let numbers = map (\c -> fromJust (c `elemIndex` "roygbv")) program
      counts = M.fromListWith (+) ((,1) <$> numbers)
      f _k [] = 0
      f k1 (k2:ks) =
          case M.lookup k2 counts of
            Nothing -> f k1 ks
            Just c -> step k1 k2 + (c-1)*6 + f k2 ks
      step a b = (b-a-1)`mod`6 + 1
      answer = f 0 [0,5,4,3,2,1]
  in answer


main = do
  [program] <- lines <$> readFile "2.txt"
  print $ part1 program
  print $ part1fast program
  print $ part2 program
  print $ part2fast program
  
  
newtype Program = Program String
  deriving (Show)

instance Arbitrary Program where
  arbitrary = do
      n <- (3+) <$> arbitrarySizedNatural
      Program <$> replicateM n (elements "roygbv")
  shrink (Program [_]) = []
  shrink (Program (p:ps)) = [Program ps]

prop_part1 :: Program -> Bool
prop_part1 (Program program) = part1 program == part1fast program

prop_part2 :: Program -> Bool
prop_part2 (Program program) = part2 program == part2fast program
