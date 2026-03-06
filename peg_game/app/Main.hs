module Main where

main :: IO ()
main = putStrLn "Hello, Haskell!"

data Peg = Peg {
    filled :: Bool,
    row :: Int,
    links :: [Peg]
} deriving Show

type PegIdentity = Int
type Board = [(PegIdentity, Peg)]

data Link = Link {
    directLink :: Peg,
    jumpLink :: Peg
}

getPeg :: Board -> Int -> Peg
getPeg brd identity = snd (head [ x | x <- brd, fst x == identity]) 

newBoard :: Int -> Board
newBoard rows
    | rows < 5 = newBoard 5 
    | otherwise = concat [[ (x, Peg { filled = True, row = fst tups, links = [] }) | x <- snd tups]| tups <- zip [1..] (map reverse (zipWith addRows (scanl1 (+) rng) rng))]
    where   rng = [1..rows]

addRows :: Int -> Int -> [Int]
addRows _ 0 = []
addRows currentValue rowNum = currentValue:addRows (currentValue - 1) (rowNum - 1)
 