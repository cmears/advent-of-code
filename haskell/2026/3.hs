import Control.Monad
import Data.List
import qualified Data.Set as S

main = do
  rows <- lines <$> readFile "3.txt"
  let s = S.fromList $ [ (r,c) | (r,cs) <- zip [0..] rows, (c,x) <- zip [0..] cs, x == '#' ]
  print $ part1 s
  print $ part2 s

part1 s =
  let xs = S.toList s
      squares = do
         (r1,c1) <- xs
         (r2,c2) <- xs
         guard $ r1 < r2
         guard $ c1 < c2
         guard $ abs (r1-r2) == abs (c1-c2)
         guard $ (r1,c2) `S.member` s
         guard $ (r2,c1) `S.member` s
         pure ((r1,c1),(r2,c2))
  in length squares

part2 s =
  let xs = S.toList s
      squares = do
         (r1,c1) <- xs
         (r2,c2) <- xs
         guard $ r1 <= r2
         guard $ c1 < c2
         let (dr,dc) = (r2-r1, c2-c1)
         let (p3@(r3,c3)) = (r2+dc, c2-dr)
         let (p4@(r4,c4)) = (r3-dr, c3-dc)
         guard $ p3 `S.member` s
         guard $ p4 `S.member` s
         pure ((r1,c1),(r2,c2))
  in length squares
