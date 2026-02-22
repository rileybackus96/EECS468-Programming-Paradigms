--EECS 468 Assignment 8
--Description: The compiler I used will take in input and parse it
--Inputs: A equation givin by user
--Output: A Float that is the output of the parsed equation
--Collaberators: Ryan Pereira
--Code Sources: Lecture slides, Chatgpt
--Author: Riley Backus
--Creation Date: 11/22/2025 


-- Define all the operators. This is code from slides
data Op = Add | Sub | Mul | Div | Mod | Exp
    deriving (Eq)
instance Show Op where
    show Add = "+"
    show Sub = "-"
    show Mul = "*"
    show Div = "/"
    show Mod = "%"
    show Exp = "**"

-- Define all tokens that can be parsed. Slides code
--Can be operator, number, or parentheses
data Token = Num Int | Op Op | LeftParen | RightParen
    --i had to add this line in order for it to work
    deriving (Eq)
instance Show Token where
    show (Num n) = show n
    show (Op o) = show o
    show LeftParen = "("
    show RightParen = ")"

--This is the fully expanded parseTokens from the slides
--This takes in a string and makes a token
parseTokens :: String -> [Token]
parseTokens [] = []
parseTokens ('*' : '*' : xs) = Op Exp : parseTokens xs
parseTokens ('%' : xs) = Op Mod : parseTokens xs
parseTokens ('/' : xs) = Op Div : parseTokens xs
parseTokens ('*' : xs) = Op Mul : parseTokens xs
parseTokens ('-' : xs) = Op Sub : parseTokens xs
parseTokens ('+' : xs) = Op Add : parseTokens xs
parseTokens ('(' : xs) = LeftParen : parseTokens xs
parseTokens (')' : xs) = RightParen : parseTokens xs

--This parses multiple digit numbers and concats them together
parseTokens (c:xs)
    | c >= '0' && c <= '9' = 
        let (digits, rest) = spanDigits (c:xs)
        in Num (read digits) : parseTokens rest
    | c == ' ' = parseTokens xs
    | otherwise = error ("Invalid character: " ++ [c])

--helper function to collect consecutive digit characters
spanDigits :: String -> (String, String)
spanDigits [] = ([], [])
spanDigits (c:cs)
    | c >= '0' && c <= '9' = let (ds, rest) = spanDigits cs in (c:ds, rest)
    | otherwise = ([], c:cs)

--Slide 12. Also has a few lines added in order to work properly
parseNumbers :: [Token] -> [Token]
parseNumbers [] = []
parseNumbers (Num n : rest) = merge n rest
parseNumbers (t : rest) = t : parseNumbers rest

--This function takes an int then creates a token. This merges multiple digit numbers
merge :: Int -> [Token] -> [Token]
merge acc (Num d : rest) = merge (acc * 10 + d) rest
merge acc rest = Num acc : rest

--This function is responsible for creating a Negative token.
--it looks for a negative sign in front of a number that doesnt need subtracting
--This function took a lot of tweaking and needed help from Chatgpt in order to perfect
createNegative :: [Token] -> [Token]
createNegative = go True
  where
    go _ [] = []
    go expectUnary (Op Sub : Num n : rest)
        | expectUnary = Num (-n) : go False rest
    go expectUnary (Op Sub : LeftParen : rest)
        | expectUnary = Num (-1) : Op Mul : LeftParen : go True rest
    go _ (Num n : rest) = Num n : go False rest
    go _ (LeftParen : rest) = LeftParen : go True rest
    go _ (RightParen : rest) = RightParen : go False rest
    go _ (Op o : rest) = Op o : go True rest

--Code from Slides
data Expr = Val Int | App Op Expr Expr  
instance Show Expr where
    show (Val n) = show n
    show (App o l r) = brak l ++ show o ++ brak r
        where
            brak (Val n) = show n
            brak e = "(" ++ show e ++ ")"

--This is responsible for having a hierachy scheme. Ryan helped me think of implementing this
operatorPrecedenceRank :: Op -> Int
operatorPrecedenceRank Exp = 4
operatorPrecedenceRank Mul = 3
operatorPrecedenceRank Div = 3
operatorPrecedenceRank Mod = 3
operatorPrecedenceRank Add = 2
operatorPrecedenceRank Sub = 2
rightAssoc :: Op -> Bool
rightAssoc Exp = True
rightAssoc _   = False

--This is the Shunt function from the slides
shunt :: ([Token], [Token]) -> [Token]
-- Base Case: both stack and token list are empty
shunt ([],[]) = []
shunt (stk,[]) = reverse stk
shunt (stk, (Num x : xs)) = Num x : shunt (stk,xs)
--The rest of the shunt program was finished with the help of Ryan and Chatgpt
shunt (stk, Op o : xs) =
    let (popped, rest) = span shouldPop stk
    in popped ++ shunt (Op o : rest, xs)
  where
    shouldPop (Op o2) =
         operatorPrecedenceRank o2 > operatorPrecedenceRank o
      || (operatorPrecedenceRank o2 == operatorPrecedenceRank o
          && not (rightAssoc o))
    shouldPop _ = False

--left paren pushed
shunt (stk, LeftParen : xs) =
    shunt (LeftParen : stk, xs)

--right paren pops until '('
shunt (stk, RightParen : xs) =
    let (popped, rest) = break (== LeftParen) stk
    in case rest of
         [] -> error "Mismatched parentheses"
         (_:stkTail) -> popped ++ shunt (stkTail, xs)


--slide 22. Applies the different operators to 2 float values
apply :: Op -> Float -> Float -> Float
apply Add x y = x + y
apply Sub x y = x - y
apply Mul x y = x * y
apply Div x y = x / y
apply Mod x y = x - (fromIntegral(floor (x/y)) * y)
apply Exp x y = x ** y


--Code from slide 23
rpn :: ([Float], [Token]) -> Float
rpn ([x], []) = x
--push the result back onto the stack.
rpn (stk, (Num n : xs)) = rpn (fromIntegral n : stk, xs)
rpn (x:y:stkTail, Op o : xs) = rpn (apply o y x : stkTail, xs)
rpn _ = error "Operator does not have a operand"

--I found it easiest to change the original Int -> Float, to take as an input
parse :: String -> Float
--This applies all the parsing techniques in order to start solving it
parse xs =
    let tokens = parseTokens xs
        numbers = parseNumbers tokens
        fixed = createNegative numbers
        rpnTokens = shunt ([], fixed)
    in rpn ([], rpnTokens)

--This was needed in order to take in input from user to parse
main :: IO ()
main = do
    putStrLn "Enter an equation: "
    input <- getLine
    print (parse input)