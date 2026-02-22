{-
EECS 468 Assignment 7
Description: 2 Part assignment. The first part being basic haskell functions, the 2nd being a combination and permutations functionality
Inputs: I dont think any since im calling them all at the bottom
Output: I have it printing the function calls that it says will be tested
Collaberators: None
Code Sources: Assignment document, Lecture slides, Chatgpt
Author: Riley Backus
Creation Date: 11/7/2025 
-}

--Part 1

--This is the starting code given in the assignment
replicate' :: Int -> a -> [a]
--n is the length given, x is the statement given to repeat
replicate' n x = [x | _ <- [1..n]]

--Given in the assignment
perfects :: Int -> [Int]
--Chatgpt helped figure out the logic of the 2nd half of this list comprehension
perfects n = [x | x <- [1..n], sum [y | y <- [1..x-1], x `mod` y == 0] == x]

--Given in the assignment
find :: Eq a => a->[(a,b)] -> [b]
--This is a finding the key "c" and then returns the value of each designated key
find key value = [v | (k,v) <- value, k == key]

--Had to search into the slides in order to define this function
positions :: Eq a => a->[a] -> [Int]
--This pretty much just calls find with a being the wanted searchable
--Then it zips it to a list that just counts up (counting the index value) 
--And returns the key, which is just the index
positions x xs = find x (zip xs [0..])

--The input is just 2 ints in a list and outputs a normal int
scalarproduct :: [Int] -> [Int] -> Int
-- This takes 2 lists as input then zips them into (x,y) then multiplies them, them sums up every multiplication
scalarproduct xs ys = sum [x * y | (x,y) <- zip xs ys]


--Part 2

--Function takes in 3 ints then returns an int
dodb :: Int -> Int -> Int -> Int
--product is how we implement the factorial, then the rest is from the formula: n! / (m!)^k
dodb n k m = product [1..n] `div` (product[1..m] ^ k)

--Takes in 2 ints then returns an int
iodb :: Int -> Int -> Int
--Figured out this the same as before, used the function of: (n + k -1)! / (k-1)! * n!
iodb n k = product[1..(n + k - 1)] `div` (product[1..(k-1)] * product[1..n])

--This takes in 2 ints then returns an int
doib :: Int -> Int -> Int
-- I used chatgpt to help with this one, I couldn't figure out how to get the formula to work nicely
doib 0 0 = 1
doib _ 0 = 0
doib 0 _ = 0
doib n k = k * doib (n-1) k + doib (n-1) (k-1)

--Takes in 2 ints then returns an int
ioib :: Int -> Int -> Int
--I had most of this part figured out but i used chatgpt on how to set up the restriction for if n < 0
ioib 0 _ = 1
ioib _ 0 = 0
ioib n k 
    |n < 0 = 0
    | otherwise = ioib n (k-1) + ioib (n-k) k


--This is how im testing all my functions, im copying my code and putting it into a compiler
--I had no clue how to run it here on VScode. I've sent a email out to ask about if this was fine to submit for testing.
main :: IO ()
main = do 
    putStrLn "Replicate Function:"
    print (replicate' 5 "test code")
    putStrLn "Perfects Function:"
    print (perfects 9000)
    putStrLn "Find Function:"
    print (find 'c' [('a',1),('b',2),('c',3),('b',4),('c',25)])
    putStrLn "Positions Function:"
    print (positions 1 [1,0,0,1,0,1,1,0])
    putStrLn "ScalarProduct Function:"
    print (scalarproduct [-1,2,3] [-4,-5,6])
    putStrLn "Part 2"
    putStrLn "dodb"
    print (dodb 6 3 2)
    putStrLn "iodb"
    print (iodb 12 6)
    putStrLn "doib"
    print (doib 5 4)
    putStrLn "ioib"
    print (ioib 5 3)