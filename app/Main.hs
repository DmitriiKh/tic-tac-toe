module Main where

import Data.Set (fromList, size)
import Data.Maybe (listToMaybe, mapMaybe)
import Control.Lens ((.~), (&), ix, (^?))
import Prelude hiding (lines)

-- Game logic (begins)
data Player = X | O deriving (Show, Eq, Ord)
data Empty = E deriving (Show, Eq)
data Place = P Player | Empty deriving (Eq, Ord)

type Line = (Place, Place, Place)
type Row = Line
type Column = Line
type Diagonal = Line
type Board = (Row, Row, Row)
type Position = (Int, Int)

rows :: Board -> [Row]
rows (r1, r2, r3) = [r1, r2, r3]

columns :: Board -> [Column]
columns ((a1, a2, a3), (b1, b2, b3), (c1, c2, c3)) =
    [(a1, b1, c1), (a2, b2, c2), (a3, b3, c3)]

diagonals :: Board -> [Diagonal]
diagonals ((a1, _, a3), (_, b2, _), (c1, _, c3)) =
    [(a1, b2, c3), (a3, b2, c1)]

lines :: Board -> [Line]
lines board = rows board ++ columns board ++ diagonals board

victory :: Board -> Maybe Player
victory board = first $ winners $ lines board
    where
        winner :: Line -> Maybe Player
        winner (P x, P y, P z)
            | x == y && y == z = Just x
        winner _ = Nothing
        winners :: [Line] -> [Player]
        winners = mapMaybe winner
        first :: [Player] -> Maybe Player
        first = listToMaybe

winIsImpossible :: Board -> Bool
winIsImpossible board = all blocked $ lines board
    where
        blocked :: Line -> Bool
        blocked (x, y, z) = size (fromList (filter (/= Empty) [x, y, z])) > 1

available :: Board -> Position -> Bool
available board (r, c) =
    let el = board ^? ix r . ix c
    in el == Just Empty

update :: Board -> Position -> Player -> Board
update board (r, c) player =
    board & ix r . ix c .~ P player
-- Game logic (ends)

-- Player inteface (begins)
instance Show Place where
    show (P X) = "X"
    show (P O) = "O"
    show Empty = "."

showBoard :: Board -> String
showBoard (r1, r2, r3) =
    "  1 2 3\n" ++
    "a " ++ showRow r1 ++ "\n" ++
    "b " ++ showRow r2 ++ "\n" ++
    "c " ++ showRow r3 ++ "\n"
    where
        showRow :: (Place, Place, Place) -> String
        showRow (a, b, c) = concat [show a, " ", show b, " ", show c]

strToPosition :: String -> Maybe Position
strToPosition "a1" = Just (0,0)
strToPosition "a2" = Just (0,1)
strToPosition "a3" = Just (0,2)
strToPosition "b1" = Just (1,0)
strToPosition "b2" = Just (1,1)
strToPosition "b3" = Just (1,2)
strToPosition "c1" = Just (2,0)
strToPosition "c2" = Just (2,1)
strToPosition "c3" = Just (2,2)
strToPosition _    = Nothing

play :: Board -> Player -> IO ()
play board player = do
    putStrLn "--------------------"
    putStrLn $ "Your turn, " ++ show player ++ "! Choose your move:"
    move <- getLine
    putStrLn $ show player ++ " chose move: " ++ move
    case strToPosition move of
        Just pos -> 
            if not (available board pos)
                then do
                    putStrLn "Position already taken. Please choose another position."
                    play board player
                else
            let newBoard = update board pos player
            in do
                putStr $ showBoard newBoard
                case victory newBoard of
                    Just p -> putStrLn $ show p ++ " wins! Game over!"
                    Nothing -> if winIsImpossible newBoard then putStrLn "It's a draw! Game over!" else play newBoard (if player == X then O else X)
        Nothing -> do
            putStrLn "Invalid move. Please enter a valid position (e.g., a1, b2, c3)."
            play board player
-- Player inteface (ends)

main :: IO ()
main = do
    let initBoard = ( (Empty, Empty, Empty)
                    , (Empty, Empty, Empty)
                    , (Empty, Empty, Empty)
                    )
    let initPlayer = X
    
    putStr $ showBoard initBoard
    putStrLn "Will you play? ([y]/n)"
    answer <- getLine
    if answer == "y" || answer == ""
        then do
            play initBoard initPlayer
        else putStrLn "Goodbye!"
