module Main where
import Data.Maybe (fromJust, isJust)

main :: IO ()
main = putStrLn "Hello, Haskell!"

data Peg = Peg {
    filled :: Bool,
    row :: Int,
    links :: [Link]
} deriving Show

type PegIdentity = Int
type Board = [(PegIdentity, Peg)]

data Link = Link {
    directLink :: Int,
    jumpLink :: Int
} deriving Show

getPeg :: Board -> Int -> Peg
getPeg brd identity = snd (head [ x | x <- brd, fst x == identity]) 

getBoardMax :: Board -> Int
getBoardMax brd = fst (last brd)

checkLinks :: Int -> Int -> Int -> Bool
checkLinks x y mx
    | x < 0 = False
    | x > mx = False
    | y < 0 = False
    | y > mx = False
    | otherwise = True

initBoard :: Int -> Board
initBoard rows
    | rows < 5 = initBoard 5
    | otherwise = newBoard rows

topLeftLink :: Int -> Int -> Int -> Maybe Link
topLeftLink pgId max r
    | check == True = Just Link { directLink = topLeftJumped, jumpLink = topLeftJump }
    | otherwise = Nothing
    where   topLeftJumped = pgId - r
            topLeftJump = pgId - (topLeftJumped - 1)
            check = (checkLinks topLeftJumped topLeftJump max)

initLinks :: Int -> Int -> Int -> [Link]
initLinks pgId max r
    | isJust potentialLink = [fromJust potentialLink]
    | otherwise = []
    where potentialLink = topLeftLink pgId max r 

newBoard :: Int -> Board
newBoard rows = concat [[ (x, Peg { filled = True, row = fst tups, links = initLinks x max (fst tups) }) | x <- snd tups]| tups <- zip [1..] (map reverse (zipWith addRows (scanl1 (+) rng) rng))]
    where   rng = [1..rows]
            max = last (scanl1 (+) rng)

addRows :: Int -> Int -> [Int]
addRows _ 0 = []
addRows currentValue rowNum = currentValue:addRows (currentValue - 1) (rowNum - 1)
 