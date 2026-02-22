--EECS 468 Assignment 9
--Description: A Haskell program that can play the game of Nim
--Inputs: Constantly asks the user for a line number, and amount they want to remove till the game is over
--Output: The current status of the nim board after every turn
--Collaberators: None
--Code Sources: Chatgpt
--Author: Riley Backus
--Creation Date: 12/01/2025

--I didn't fully test out a full game. all the online compilers i used HATED taking in that many run time inputs, so I've only test a turn or 2

--imports given in the assignment description
import Data.Char (isDigit)
import Data.Char (digitToInt)

--What needs defined in the assignment description
type Board = [Int]
initial :: Board
initial = [5,4,3,2,1]

--play function from assignment description
play :: Board -> Int -> IO()

--gets input from players
play board player = do 
    --this checks if the game is over
    if gameover board
        then putStrLn ("Player " ++ show (switch player) ++ " wins")
        --if the game is still going it asks the players for their moves, then redoes this function with the new graph
        else do
            putStrLn ""
            putStrLn ("Player " ++ show player ++ "'s turn")
            putStrLn "Current board:"
            printboard board
            row <- askrow board
            amount <- askremove board row
            let updated = updateBoard board row amount
            play updated (switch player)


--switches active player
switch :: Int -> Int
switch 1 = 2
switch 2 = 1

--checks if the game is over by looking for all zeros
gameover :: Board -> Bool
gameover = all (==0)

--prints the current board state
printboard :: Board -> IO ()
printboard board = 
--this line i used chatgpt to remind myself how to create x amount of characters in a string
    mapM_ printrow (zip [1..] board)
    where
        printrow (i,n) = putStrLn (show i ++ ": " ++ replicate n '*')

--ask the players what row they want selected
askrow :: Board -> IO Int
askrow board = do
    putStr ""
    putStr "Choose a row 1-5: "
    input <- getLine
    --this checks if a valid row
    if validrow input board
        then return (read input)
        else do
            putStrLn "Invalid row"
            askrow board
--this checks if the row is valid. Chatgpt helped write this function
validrow :: String -> Board -> Bool
validrow s board = 
    all isDigit s &&
    let r = read s
    in r >= 1 && r <= length board && board !! (r-1) > 0

--asks the player how many * they want to remove from their selected row
askremove :: Board -> Int -> IO Int
askremove board row = do
    putStr ""
    putStr ("How many * to remove from row " ++ show row ++ ": ")
    input <- getLine
    --this checks if valid
    if validremove input (board !! (row -1))
        then return (read input)
        else do
            putStrLn "Invalid amount"
            askremove board row

--I also need Chatgpt's help on this checks
validremove :: String -> Int -> Bool
validremove s heap = 
    all isDigit s &&
    let n = read s
    in n >= 1 && n <= heap

--This updates the board between every players turn
--Chatgpt helped me figure out how to update the board
updateBoard :: Board -> Int -> Int -> Board
updateBoard board row amount = 
    take (row - 1) board ++
    [board !! (row - 1) - amount] ++
    drop row board

--This is how i was able to test my code in a online compiler
main :: IO ()
main = do
    play initial 1