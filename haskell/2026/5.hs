{-# LANGUAGE ViewPatterns #-}

import Util

import Data.List
import qualified Data.Set as S
import Text.Printf

ex = "[9] [*9] [/2] [1->9] [oct] [bksp]"

data Button = Append Integer
            | Multiply Integer
            | Divide Integer
            | Replace Char Char
            | Octalify
            | Backspace
  deriving (Show)

parseButton = parseButton' . init . drop 1
parseButton' :: String -> Button
parseButton' (submatches "^(.)$" -> Just [x]) = Append (read x)
parseButton' (submatches "^\\*(.)$" -> Just [x]) = Multiply (read x)
parseButton' (submatches "^/(.)$" -> Just [x]) = Divide (read x)
parseButton' (submatches "^(.)->(.)$" -> Just [[x],[y]]) = Replace x y
parseButton' (submatches "^oct$" -> Just []) = Octalify
parseButton' (submatches "^bksp$" -> Just []) = Backspace

executeButton :: Button -> Integer -> Integer
executeButton (Append i) x = x * 10 + i
executeButton (Multiply i) x = x * i
executeButton (Divide i) x = x `div` i
executeButton (Replace i j) x = let s = show x in read (map (\c -> if c == i then j else c) s)
executeButton (Octalify) x = read (printf "%o" x)
executeButton (Backspace) x = x `div` 10

safeExecuteButton b x =
    let y = executeButton b x
    in if length (show y) > 4 then x else y

reachable :: [Button] -> Int -> Integer -> [Integer]
reachable buttons 0 x = [x]
reachable buttons n x = concatMap (\b -> let y = executeButton b x in y : reachable buttons (n-1) y) buttons

reachable2 buttons = reachable2' S.empty [0]
  where
    reachable2' :: S.Set Integer -> [Integer] -> S.Set Integer
    reachable2' seen [] = seen
    reachable2' seen (x:xs) | x `S.member` seen = reachable2' seen xs
    reachable2' seen (x:xs) =
      let ys = map (\b -> safeExecuteButton b x) buttons
      in reachable2' (S.insert x seen) (ys++xs)
