import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Void
import System.Environment (getArgs)

type Id = String

data Term 
  = Var Id
  | App Term Term
  | Lambda Id Term 
  deriving (Show, Eq)

ex01 :: Term
ex01 = Lambda "x" (Lambda "y" (Var "x"))

-- ghci> ex01
-- Lambda "x" (Lambda "y" (Var "x"))

subst :: Id -> Term -> Term -> Term
subst id term (Var id')
  | id == id' = term
  | otherwise = Var id'
subst id term (App term1 term2) = 
  App (subst id term term1) (subst id term term2)
subst id term (Lambda id' term')
  | id == id' = Lambda id' term'
  | otherwise = Lambda id' (subst id term term')

-- ghci> subst "x" (Var "y") (Var "x")
-- Var "y"
-- ghci> subst "y" (Var "z") (App (Var "x") (Var "y"))
-- App (Var "x") (Var "z")

remove :: Id -> [Id] -> [Id]
remove _ [] = []
remove id (hd:tl)
  | id == hd  = remove id tl
  | otherwise = hd : remove id tl

-- ghci> remove "x" ["y", "x", "z", "x"]
-- ["y","z"]

free :: Term -> [Id]
free (Var id) = [id]
free (App term1 term2) = free term1 ++ free term2
free (Lambda id term) = remove id (free term)

-- ghci> free (Lambda "x" (App (Var "x") (Var "y")))
-- ["y"]

vars :: Term -> [Id]
vars (Var id) = [id]
vars (App term1 term2) = vars term1 ++ vars term2
vars (Lambda id term) = id : vars term

-- ghci> vars (Lambda "x" (App (Var "x") (Var "y")))
-- ["x","x","y"]

fresh' :: [Id] -> Int -> Id
fresh' ids index = 
  if ("n" ++ show index) `elem` ids 
  then fresh' ids (index + 1)
  else "n" ++ show index

fresh :: [Id] -> Id
fresh ids = fresh' ids 0

-- ghci> fresh ["n0", "x", "n1"]
-- "n2"

casubst :: Id -> Term -> Term -> [Id] -> Term
casubst id term (Var id')
  | id == id' = term
  | otherwise = Var id'
casubst id term (App term1 term2) avoid = 
  App (casubst id term term1 avoid) (casubst id term term2 avoid)
casubst id term (Lambda id' term') avoid
  | id == id' = Lambda id' term'
  | id' `elem` free term =
      let id'' = fresh avoid
          term'' = casubst id' (Var id'') term' (id'' : avoid)
      in Lambda id'' (casubst id term term'' (id'' : avoid))
  | otherwise = Lambda id' (casubst id term term' avoid)

-- ghci> casubst "x" (Var "y") (Lambda "y" (App (Var "y") (Var "x"))) ["x", "y"]
-- Lambda "n0" (App (Var "n0") (Var "y"))

reduce1' :: Term -> [Id] -> Maybe Term
reduce1' (Var _) _ = Nothing
reduce1' (App (Lambda id term) term') avoid = 
  Just (casubst id term' term avoid)
reduce1' (App term1 term2) avoid = 
  case reduce1' term1 avoid of
    Just term1' -> Just (App term1' term2)
    Nothing -> case reduce1' term2 avoid of
      Just term2' -> Just (App term1 term2')
      Nothing -> Nothing
reduce1' (Lambda id term) avoid = 
  case reduce1' term avoid of
    Just term' -> Just (Lambda id term')
    Nothing -> Nothing

reduce1 :: Term -> Maybe Term
reduce1 t = reduce1' t (vars t)

x = Var "x"
y = Var "y"
z = Var "z"
term1 = Lambda "x" x
term2 = App term1 term1
term3 = Lambda "y" (Lambda "x" term2)
term4 = App term3 term1

-- ghci> reduce1 term1
-- Nothing
-- ghci> reduce1 term2
-- Just (Lambda "x" (Var "x"))
-- ghci> reduce1 term3
-- Just (Lambda "y" (Lambda "x" (Lambda "x" (Var "x"))))

reduce :: Term -> Term
reduce term = case reduce1 term of
  Nothing -> term
  Just term' -> reduce term'

-- ghci> reduce term4
-- Lambda "x" (Lambda "x" (Var "x"))

omegaTerm :: Term
omegaTerm = App (Lambda "x" (App (Var "x") (Var "x"))) 
                (Lambda "x" (App (Var "x") (Var "x")))

reduceFor :: Int -> Term -> Term
reduceFor 0 term = term
reduceFor n term = case reduce1 term of
  Nothing -> term
  Just term' -> reduceFor (n - 1) term'

-- ghci> reduceFor 3 omegaTerm
-- App (Lambda "x" (App (Var "x") (Var "x"))) (Lambda "x" (App (Var "x") (Var "x")))

type Parser = Parsec Void String

sc :: Parser ()
sc = L.space space1 empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: String -> Parser String
symbol = L.symbol sc

identifier :: Parser String
identifier = lexeme ((:) <$> letterChar <*> many alphaNumChar)

termParser :: Parser Term
termParser = application

application :: Parser Term
application = do
  t1 <- atom
  ts <- many atom
  return $ foldl App t1 ts

atom :: Parser Term
atom = try (do
         symbol "\\"
         id <- identifier
         symbol "."
         body <- termParser
         return (Lambda id body))
    <|> (Var <$> identifier)
    <|> between (symbol "(") (symbol ")") termParser

parseLambda :: String -> Either (ParseErrorBundle String Void) Term
parseLambda = parse (sc >> termParser <* eof) ""

-- ghci> parseTest termParser "\\x.x"
-- Lambda "x" (Var "x")
-- ghci> parseTest termParser "(\\x.x) y"
-- App (Lambda "x" (Var "x")) (Var "y")

main :: IO ()
main = do
  args <- getArgs
  case args of
    [input] -> process input (-1)
    [input, stepsStr] -> process input (read stepsStr)
    _ -> putStrLn "Usage: runhaskell lab12.hs \"<lambda_term>\" [max_steps]"
  where
    process input maxSteps = case parseLambda input of
      Left err -> putStrLn $ errorBundlePretty err
      Right ast -> do
        putStrLn $ "Parsed AST: " ++ show ast
        if maxSteps < 0
          then putStrLn $ "Result: " ++ show (reduce ast)
          else putStrLn $ "Result: " ++ show (reduceFor maxSteps ast)