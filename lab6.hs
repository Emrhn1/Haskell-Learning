data NatB2 = ZeroB2 | Double NatB2 | DoubleAddOne NatB2 deriving (Show)


instance Eq NatB2 where
    ZeroB2 == ZeroB2 = True
    (Double n1) == (Double n2) = n1 == n2
    (DoubleAddOne n1) == (DoubleAddOne n2) = n1 == n2
    _ == _ = False

--ghci> ZeroB2 == ZeroB2
--True
--ghci> Double ZeroB2 == Double ZeroB2
--True
--ghci> Double ZeroB2 == DoubleAddOne ZeroB2
--False

data Complex a = Complex a a deriving (Show, Eq)

instance (Num a) => Num (Complex a) where
    (Complex r1 i1) + (Complex r2 i2) = Complex (r1 + r2) (i1 + i2)
    (Complex r1 i1) * (Complex r2 i2) = Complex (r1 * r2 - i1 * i2) (r1 * i2 + r2 * i1)
    fromInteger n = Complex (fromInteger n) 0
    abs (Complex r i) = undefined
    signum = undefined
    negate (Complex r i) = Complex (-r) (-i)

--ghci> let c1 = Complex 2 3
--ghci> let c2 = Complex 1 4
--ghci> c1 + c2
--Complex 3 7
--ghci> c1 * c2
--Complex (-10) 11

class MyOrd a where
    myLess :: a -> a -> Bool

instance MyOrd Int where
    myLess x y = x < y

instance (MyOrd a) => MyOrd [a] where
    myLess [] [] = False
    myLess [] _  = True
    myLess _ []  = False
    myLess (x:xs) (y:ys) = myLess x y || (not (myLess y x) && myLess xs ys)

mysort :: MyOrd a => [a] -> [a]
mysort [] = []
mysort (x:xs) = insert x (mysort xs)
  where insert x [] = [x]
        insert x (y:ys) = if myLess x y then x : y : ys else y : insert x ys


data Nat = Zero | Succ Nat deriving (Eq) 

instance Show Nat where
    show Zero = "o"
    show (Succ n) = 's' : show n


instance Ord Nat where
    Zero <= _ = True
    (Succ _) <= Zero = False
    (Succ n) <= (Succ m) = n <= m

class MyNum a where
    toInt :: a -> Int

--ghci> let n1 = Succ (Succ Zero)  
--ghci> let n2 = Succ Zero          
--ghci> n1
--sso
--ghci> n1 + n2
--ssso    

instance MyNum Nat where
    toInt Zero = 0
    toInt (Succ n) = 1 + toInt n

--ghci> toInt n1
--2
--ghci> toInt (n1 + n2)
--3

instance Num Nat where
    n1 + Zero = n1
    n1 + (Succ n2) = Succ (n1 + n2)
    (*) = undefined 
    fromInteger 0 = Zero
    fromInteger n = Succ (fromInteger (n-1))
    abs n = n
    signum Zero = Zero
    signum _ = Succ Zero
    negate _ = error "Natural numbers cannot be negative"


data Arb a = Leaf | Node a (Arb a) (Arb a)

instance (Show a) => Show (Arb a) where
    show Leaf = "()"
    show (Node val left right) = "(" ++ show val ++ show left ++ show right ++ ")"

--ghci> let t = Node 10 (Node 5 Leaf Leaf) (Node 20 Leaf Leaf)
--ghci> t
--(10(5()())(20()()))

instance (Eq a) => Eq (Arb a) where
    Leaf == Leaf = True
    (Node v1 l1 r1) == (Node v2 l2 r2) = v1 == v2 && l1 == l2 && r1 == r2
    _ == _ = False

--ghci> t == t
--True

class Pretty a where
    prettyPrint :: a -> String

instance Pretty Nat where
    prettyPrint n = "Peano: " ++ show n

instance (Show a) => Pretty (Arb a) where
    prettyPrint t = "Tree: " ++ show t

--ghci> prettyPrint n1
--"Peano: sso"    


data List a = Nil | Cons a (List a) deriving (Show)

instance (Eq a) => Eq (List a) where
    Nil == Nil = True
    (Cons x xs) == (Cons y ys) = x == y && xs == ys
    _ == _ = False

--ghci> let l = Cons 1 (Cons 2 (Cons 3 Nil))
--ghci> l
--Cons 1 (Cons 2 (Cons 3 Nil))

instance Functor List where
    fmap _ Nil = Nil
    fmap f (Cons x xs) = Cons (f x) (fmap f xs)

--ghci> fmap (*2) l
--Cons 2 (Cons 4 (Cons 6 Nil))