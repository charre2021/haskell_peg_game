module Main where

main :: IO ()
main = putStrLn "Hello, Haskell!"

data Peg = Peg {
    pegId :: Int,
    filled :: Bool,
    row :: Int,
    links :: [Peg]
} deriving Show

data Link = Link {
    directLink :: Peg,
    jumpLink :: Peg
}

data Board = Board {
    rows :: Int,
    pegs :: [Peg]
} deriving Show

newPeg :: Int -> Bool -> Int -> Peg
newPeg i f r = Peg { pegId = i, filled = f, row = r, links = []}

newBoard :: Int -> Board
newBoard rows
    | rows < 5 = error "Not enough rows"
    | otherwise = Board { rows = rows, 
    pegs = concat [[ newPeg x True (fst tups)  | x <- snd tups] 
    | tups <- zip [1..] (map reverse (zipWith addRows rng (scanl1 (+) rng)))] }
    where   rng = [1..rows]

addRows :: Int -> Int -> [Int]
addRows 0 _ = []
addRows rowNum currentValue = currentValue:addRows (rowNum - 1) (currentValue - 1)