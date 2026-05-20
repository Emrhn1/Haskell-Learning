import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Void
import Control.Monad.State
import System.Random

type Parser = Parsec Void String

data Expr
  = Var String
  | NumLit Integer
  | BinOp Char Expr Expr
  | Lambda String Expr
  | App Expr Expr
  deriving (Show, Eq)

sc :: Parser ()
sc = L.space space1 empty empty

--ghci> parseTest sc "   "
--()

lexeme :: Parser a -> Parser a  
lexeme = L.lexeme sc

--ghci> parseTest (lexeme (char '+')) " + "
--'+'

symbol :: String -> Parser String
symbol = L.symbol sc

--ghci> parseTest (symbol "+") " + "
--"+"

identifier :: Parser String
identifier = lexeme ((:) <$> (letterChar <|> char '_') <*> many alphaNumChar)

--ghci> parseTest identifier "myVar123"
--"myVar123"

expr :: Parser Expr
expr = addition

--ghci> parseTest expr "x + y * (z -> z) 10"
--BinOp '+' (Var "x") (BinOp '*' (Var "y") (App (Lambda "z" (Var "z")) (NumLit 10)))

addition :: Parser Expr
addition = do
  left <- multiplication
  rest <- many ((,) <$> (char '+' *> sc) <*> multiplication)
  return $ foldl (\acc (op, next) -> BinOp '+' acc next) left rest

--ghci> parseTest addition "a + b"
--BinOp '+' (Var "a") (Var "b")  

multiplication :: Parser Expr
multiplication = do
  left <- application
  rest <- many ((,) <$> (char '*' *> sc) <*> application)
  return $ foldl (\acc (op, next) -> BinOp '*' acc next) left rest

--ghci> parseTest multiplication "x * 5"
--BinOp '*' (Var "x") (NumLit 5) 

application :: Parser Expr
application = do
  f <- atom
  args <- many atom
  return $ foldl App f args

--ghci> parseTest application "f x"
--App (Var "f") (Var "x")  

atom :: Parser Expr
atom = (NumLit <$> lexeme L.decimal)
   <|> try (Lambda <$> (identifier <* symbol "->") <*> expr)
   <|> (Var <$> identifier)
   <|> between (symbol "(") (symbol ")") expr

--ghci> parseTest atom "x"
--Var "x"
--ghci> parseTest atom "42"
--NumLit 42

type Stack = [Integer]

stackCalc :: StateT Stack IO Integer
stackCalc = do
  r1 <- liftIO $ randomRIO (1, 100)
  r2 <- liftIO $ randomRIO (1, 100)
  
  modify (\s -> r1 : r2 : s)
  
  currentStack <- get
  return (product currentStack)

--ghci> runStateT stackCalc []
-- (2745,[61,45])
