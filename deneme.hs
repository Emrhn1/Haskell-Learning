add :: Int -> Int -> Int
add x y = x + y

nums = [1,2,3,4]

fac 0 = 1
fac n = n * fac (n -1)

data Device = Phone String | Tablet String Int 
    deriving (Show)

data Arb = Leaf | Node Integer Arb Arb
    deriving (Show, Eq)


height :: Arb -> Integer
height Leaf = 0
height (Node _ l r) = 1 + max (height l) (height r)

isAvl :: Arb -> Bool
isAvl Leaf = True
isAvl (Node _ left right) = abs (height left - height right) <= 1 && isAvl left && isAvl right