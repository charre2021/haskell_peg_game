module Main where
import Data.Maybe (fromJust, isJust)

main :: IO ()
main = putStrLn "Hello, Haskell!"

data Peg = Peg {
    filled :: Int,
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
checkLinks jumped jump maxNum
    | jumped < 0 = False
    | jumped > maxNum = False
    | jump < 0 = False
    | jump > maxNum = False
    | otherwise = True

initBoard :: Int -> Board
initBoard rows
    | rows < 5 = initBoard 5
    | otherwise = newBoard (pegValues rows (initAllFilled rows))  rows

initAllFilled :: Num a => Int -> [a]
initAllFilled rows = replicate rows 1

-- topLeftLink :: Int -> Int -> Int -> Maybe Link
-- topLeftLink pgId max r
--     | check = Just Link { directLink = topLeftJumped, jumpLink = topLeftJump }
--     | otherwise = Nothing
--     where   topLeftJumped = pgId - r
--             topLeftJump = pgId - (topLeftJumped - 1)
--             check = (checkLinks topLeftJumped topLeftJump max)

-- initLinks :: Int -> Int -> Int -> [Link]
-- initLinks pgId max r
--     | isJust potentialLink = [fromJust potentialLink]
--     | otherwise = []
--     where potentialLink = topLeftLink pgId max r 
-- initLinks x (getMax rows) (fst tups)

newBoard :: [Int] -> Int -> Board
newBoard pegVals rows = concat [[ (x, Peg { filled = thrd tups, row = frst tups, links = [] }) | x <- secnd tups]| tups <- zipWith addThrd (foundationalBoard rows) pegVals]

addThrd :: (Int, [Int]) -> Int -> (Int, [Int], Int)
addThrd (x,y) z = (x,y,z)

frst :: (Int, [Int], Int) -> Int
frst (x,_,_) = x

secnd :: (Int, [Int], Int) -> [Int]
secnd (_,x,_) = x

thrd :: (Int, [Int], Int) -> Int
thrd (_,_,x) = x

foundationalBoard :: Int -> [(Int, [Int])]
foundationalBoard rows = zip [1..rows] (map reverse (zipWith addRows (getTri rows) [1..rows]))

pegValues :: Int -> [Int] -> [Int]
pegValues rows empties = [switchPeg tup | tup <- zip empties (take (getMax rows) (repeat 1))]

switchPeg :: (Int, Int) -> Int
switchPeg (x, y) = if y == 0 then y else x

addRows :: Int -> Int -> [Int]
addRows _ 0 = []
addRows currentValue rowNum = currentValue:addRows (currentValue - 1) (rowNum - 1)

getTri :: Int -> [Int]
getTri rows = scanl1 (+) [1..rows]

getMax :: Int -> Int
getMax rows = last (getTri rows)
 