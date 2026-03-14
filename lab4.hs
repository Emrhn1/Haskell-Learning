data Nat = Zero | Succ Nat deriving (Show, Eq)

add :: Nat -> Nat -> Nat
add Zero n = n
add (Succ m) n = Succ (add m n)

mul :: Nat -> Nat -> Nat
mul Zero _ = Zero
mul (Succ m) n = add n (mul m n)

expo :: Nat -> Nat -> Nat
expo _ Zero = Succ Zero
expo x (Succ n) = mul x (expo x n)

comp :: Nat -> Nat -> Bool
comp Zero Zero = False
comp Zero (Succ _) = True
comp (Succ _) Zero = False
comp (Succ x) (Succ y) = comp x y

dif :: Nat -> Nat -> Nat
dif x Zero = x
dif Zero _ = Zero
dif (Succ x) (Succ y) = dif x y

impartire :: Nat -> Nat -> Nat
impartire x y
    | comp x y = Zero
    | otherwise = Succ (impartire (dif x y) y)

rest :: Nat -> Nat -> Nat
rest x y
    | comp x y = x
    | otherwise = rest (dif x y) y


convert :: Nat -> Int
convert Zero = 0
convert (Succ n) = 1 + convert n

convert' :: Int -> Nat
convert' 0 = Zero
convert' n = Succ (convert' (n-1))