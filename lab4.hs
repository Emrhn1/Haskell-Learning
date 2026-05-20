-- Emirhan Erkan 
-- Functional Programming Lab 4


data Arb = Leaf | Node Integer Arb Arb
    deriving (Show, Eq)

--let tree = Node 8 (Node 3 Leaf Leaf) (Node 10 (Node 9 Leaf Leaf) Leaf)

height :: Arb -> Integer
height Leaf = 0
height (Node _ l r) = 1 + max (height l) (height r)

--ghci> let tree = Node 8 (Node 3 Leaf Leaf) (Node 10 (Node 9 Leaf Leaf) Leaf)
--ghci> height tree
--3

isAvl :: Arb -> Bool
isAvl Leaf = True
isAvl (Node _ left right) = abs (height left - height right) <= 1 && isAvl left && isAvl right

--ghci> isAvl tree
--True

--let t = Node 10 Leaf (Node 20 Leaf (Node 30 Leaf Leaf))
rotateRight :: Arb -> Arb
rotateRight (Node x (Node y a b) c) =
    Node y a (Node x b c)
rotateRight t = t

--ghci> rotateRight t
--Node 10 Leaf (Node 20 Leaf (Node 30 Leaf Leaf))


--let t2 = Node 30 (Node 20 (Node 10 Leaf Leaf) Leaf) Leaf
rotateLeft :: Arb -> Arb
rotateLeft (Node x a (Node y b c)) =
    Node y (Node x a b) c
rotateLeft t = t

--ghci> rotateLeft t2
--Node 30 (Node 20 (Node 10 Leaf Leaf) Leaf) Leaf




--let t = Node 30 (Node 20 (Node 10 Leaf Leaf) (Node 25 Leaf Leaf)) (Node 40 (Node 35 Leaf Leaf) (Node 50 Leaf Leaf))

doubleRotateLeft :: Arb -> Arb
doubleRotateLeft (Node x a r) =
    rotateLeft (Node x a (rotateRight r))
doubleRotateLeft t = t

--ghci> doubleRotateLeft t
--Node 35 (Node 30 (Node 20 (Node 10 Leaf Leaf) (Node 25 Leaf Leaf)) Leaf) (Node 40 Leaf (Node 50 Leaf Leaf))

doubleRotateRight :: Arb -> Arb
doubleRotateRight (Node x l c) =
    rotateRight (Node x (rotateLeft l) c)
doubleRotateRight t = t

--ghci> doubleRotateRight t
--Node 25 (Node 20 (Node 10 Leaf Leaf) Leaf) (Node 30 Leaf (Node 40 (Node 35 Leaf Leaf) (Node 50 Leaf Leaf)))

left :: Arb -> Arb
left Leaf = Leaf
left (Node _ l _) = l

--ghci> left t
--Node 20 (Node 10 Leaf Leaf) (Node 25 Leaf Leaf)

right :: Arb -> Arb
right Leaf = Leaf
right (Node _ _ r) = r

--ghci> right t
--Node 40 (Node 35 Leaf Leaf) (Node 50 Leaf Leaf)

minBST :: Arb -> Integer
minBST Leaf = error "minBST called on Leaf"
minBST (Node x Leaf _) = x
minBST (Node _ l _) = minBST l

--ghci> minBST t
--10

echilibrare :: Arb -> Arb
echilibrare t@(Node x l r)
    | height l - height r > 1 =
        if height (left l) >= height (right l)
        then rotateRight t
        else doubleRotateRight t

    | height r - height l > 1 =
        if height (right r) >= height (left r)
        then rotateLeft t
        else doubleRotateLeft t

    | otherwise = t

echilibrare t = t

-- ghci> echilibrare t
-- Node 30 (Node 20 (Node 10 Leaf Leaf) (Node 25 Leaf Leaf)) (Node 40 (Node 35 Leaf Leaf) (Node 50 Leaf Leaf))
 
insertAVL :: Arb -> Integer -> Arb
insertAVL Leaf x = Node x Leaf Leaf

insertAVL (Node y l r) x
    | x < y = echilibrare (Node y (insertAVL l x) r)
    | x > y = echilibrare (Node y l (insertAVL r x))
    | otherwise = Node y l r

-- ghci> insertAVL t 5
-- Node 30 (Node 20 (Node 10 (Node 5 Leaf Leaf) Leaf) (Node 25 Leaf Leaf)) (Node 40 (Node 35 Leaf Leaf) (Node 50 Leaf Leaf))

removeAVL :: Arb -> Integer -> Arb
removeAVL Leaf _ = Leaf

removeAVL (Node y l r) x
    | x < y = echilibrare (Node y (removeAVL l x) r)
    | x > y = echilibrare (Node y l (removeAVL r x))
    | otherwise =
        case (l,r) of
            (Leaf,Leaf) -> Leaf
            (Leaf,_) -> r
            (_,Leaf) -> l
            _ ->
                let m = minBST r
                in echilibrare (Node m l (removeAVL r m))

-- ghci> removeAVL t 20
-- Node 30 (Node 25 (Node 10 Leaf Leaf) Leaf) (Node 40 (Node 35 Leaf Leaf) (Node 50 Leaf Leaf))

------------------------------------------------------------------------------------

data Nat = Zero | Succ Nat deriving (Show, Eq)

add :: Nat -> Nat -> Nat
add Zero n = n
add (Succ m) n = Succ (add m n)

--ghci> let two = Succ (Succ Zero)
--ghci> let one = Succ Zero
--ghci> add one two
--Succ (Succ (Succ Zero))

mul :: Nat -> Nat -> Nat
mul Zero _ = Zero
mul (Succ m) n = add n (mul m n)

--ghci> let three = Succ (Succ (Succ Zero))     
--ghci> mul two three
--Succ (Succ (Succ (Succ (Succ (Succ Zero)))))

expo :: Nat -> Nat -> Nat
expo _ Zero = Succ Zero
expo x (Succ n) = mul x (expo x n)

--ghci> expo three two 
--Succ (Succ (Succ (Succ (Succ (Succ (Succ (Succ (Succ Zero))))))))

comp :: Nat -> Nat -> Bool
comp Zero Zero = False
comp Zero (Succ _) = True
comp (Succ _) Zero = False
comp (Succ x) (Succ y) = comp x y

--ghci> comp two three
--True
--ghci> comp three two
--False

dif :: Nat -> Nat -> Nat
dif x Zero = x
dif Zero _ = Zero
dif (Succ x) (Succ y) = dif x y

--ghci> dif three two
--Succ Zero
--ghci> dif two three
--Zero

impartire :: Nat -> Nat -> Nat
impartire x y
    | comp x y = Zero
    | otherwise = Succ (impartire (dif x y) y)

--ghci> impartire two three
--Zero
--ghci> impartire three two
--Succ Zero

rest :: Nat -> Nat -> Nat
rest x y
    | comp x y = x
    | otherwise = rest (dif x y) y

--ghci> rest two three
--Succ (Succ Zero)
--ghci> rest three two
--Succ Zero

convert :: Nat -> Int
convert Zero = 0
convert (Succ n) = 1 + convert n

convert' :: Int -> Nat
convert' 0 = Zero
convert' n = Succ (convert' (n-1))

-- ghci> convert three
-- 3
-- ghci> convert' 5
-- Succ (Succ (Succ (Succ (Succ Zero))))

------------------------------------------------

data BExp
    = BTrue
    | BFalse
    | Var String
    | And BExp BExp
    | Or BExp BExp
    | Not BExp
    deriving (Show, Eq)

--ghci> let e = Or BTrue (And BFalse BTrue)
--ghci> e
--Or BTrue (And BFalse BTrue)

eval :: BExp -> Bool
eval BTrue = True
eval BFalse = False
eval (And a b) = eval a && eval b
eval (Or a b) = eval a || eval b
eval (Not a) = not (eval a)

--ghci> eval e
--True

simplify :: BExp -> BExp
simplify (And BTrue x) = simplify x
simplify (And x BTrue) = simplify x
simplify (And BFalse _) = BFalse
simplify (And _ BFalse) = BFalse
simplify (Or BFalse x) = simplify x
simplify (Or x BFalse) = simplify x
simplify (Or BTrue _) = BTrue
simplify (Or _ BTrue) = BTrue
simplify (Not BTrue) = BFalse
simplify (Not BFalse) = BTrue
simplify (And a b) = And (simplify a) (simplify b)
simplify (Or a b) = Or (simplify a) (simplify b)
simplify (Not a) = Not (simplify a)
simplify x = x

--ghci> simplify e
--BTrue

toCNF :: BExp -> BExp
toCNF (Or a (And b c)) =
    And (toCNF (Or a b)) (toCNF (Or a c))

toCNF (Or (And b c) a) =
    And (toCNF (Or b a)) (toCNF (Or c a))

toCNF (And a b) = And (toCNF a) (toCNF b)
toCNF (Or a b) = Or (toCNF a) (toCNF b)
toCNF (Not a) = Not (toCNF a)
toCNF x = x

--ghci> toCNF e
--And (Or BTrue BFalse) (Or BTrue BTrue)