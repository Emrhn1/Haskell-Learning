import Data.Char (toUpper)
import System.IO
import System.Environment (getArgs, getProgName)
import System.Random (randomRIO)

sequenceThree :: IO ()
sequenceThree = putStrLn "Action 1" >> putStrLn "Action 2" >> putStrLn "Action 3"

--ghci> sequenceThree
--Action 1
--Action 2
--Action 3

greetWithBind :: IO ()
greetWithBind = 
    putStrLn "First Name:" >>
    getLine >>= \firstName ->
    putStrLn "Last Name:" >>
    getLine >>= \lastName ->
    putStrLn ("Hello, " ++ firstName ++ " " ++ lastName ++ "!")

--ghci> greetWithBind
--First Name:
--Emirhan
--Last Name:
--Erkan
--Hello, Emirhan Erkan!

greetLoop :: IO ()
greetLoop = do
    putStrLn "Enter first name (leave empty to exit):"
    firstName <- getLine
    if firstName == "" 
        then return ()
        else do
            putStrLn "Enter last name:"
            lastName <- getLine
            putStrLn ("Greetings, " ++ firstName ++ " " ++ lastName ++ "!")
            greetLoop

--ghci> greetLoop
--Enter first name (leave empty to exit):
--Emirhan
--Enter last name:
--Erkan
--Greetings, Emirhan Erkan!

upperCaseLoop :: IO ()
upperCaseLoop = do
    putStrLn "Enter text (leave empty to stop):"
    input <- getLine
    if input == ""
        then return ()
        else do
            putStrLn (map toUpper input)
            upperCaseLoop

--ghci> upperCaseLoop
--Enter text (leave empty to stop):
--hello world
--HELLO WORLD
--Enter text (leave empty to stop):

readFileUpper :: FilePath -> IO ()
readFileUpper path = do
    content <- readFile path
    putStrLn (map toUpper content)

--ghci> readFileUpper "example.txt"
--(Contents of example.txt in uppercase)

guessGame :: Int -> Int -> IO ()
guessGame low high = do
    if low == high
        then putStrLn ("The hidden number is: " ++ show low)
        else do
            let mid = (low + high + 1) `div` 2
            putStrLn ("Is the number >= " ++ show mid ++ "? (yes/no)")
            answer <- getLine
            case answer of
                "yes" -> guessGame mid high
                "no" -> guessGame low (mid - 1)
                _    -> do 
                    putStrLn "Invalid input. Please type 'yes' or 'no'."
                    guessGame low high

--ghci> guessGame 1 100
--Is the number >= 50? (yes/no)
--yes
--Is the number >= 75? (yes/no)
--no
--Is the number >= 62? (yes/no)
--yes

printRandoms :: Int -> IO ()
printRandoms 0 = return ()
printRandoms n = do
    num <- randomRIO (1, 100) :: IO Int
    print num
    printRandoms (n - 1)

--ghci> printRandoms 5
--42
--17
--89

main :: IO ()
main = do
    putStrLn "--- Laboratory 9 Test Menu ---"
    putStrLn "1. Sequential Actions"
    putStrLn "2. Greeting with Bind"
    putStrLn "3. Recursive Greeting Loop"
    putStrLn "4. Uppercase Converter"
    putStrLn "5. Binary Search Guessing Game"
    putStrLn "6. Random Number Generator"
    putStrLn "Select an option (1-6):"
    choice <- getLine
    case choice of
        "1" -> sequenceThree
        "2" -> greetWithBind
        "3" -> greetLoop
        "4" -> upperCaseLoop
        "5" -> guessGame 1 100
        "6" -> do
            putStrLn "How many numbers?"
            nStr <- getLine
            printRandoms (read nStr)
        _   -> putStrLn "Invalid selection."

--ghci> main
--- Laboratory 9 Test Menu ---
--1. Sequential Actions
--2. Greeting with Bind
--3. Recursive Greeting Loop
--4. Uppercase Converter
--5. Binary Search Guessing Game
--6. Random Number Generator
--Select an option (1-6):
--2
--First Name:
--Emirhan
--Last Name:
--Erkan
--Hello, Emirhan Erkan!        