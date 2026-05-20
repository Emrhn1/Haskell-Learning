summary :: (Int, Int) -> Int -> Int -> Int
summary (x,y) a b = x + y + a + b

--ghci> summary (3,4) 2 5
--14
-----------------------------------------------

addOne :: Int -> Int 
addOne x = x + 1

multiplybyTwo :: Int -> Int
multiplybyTwo x = x * 2

result x = addOne (multiplybyTwo x)

--ghci> result 4
--9


composeList :: [a -> a] -> (a -> a)
composeList [] = id
composeList (f:fs) = f . composeList fs

--ghci> let f x = x +1
--ghci> let g x = x *2
--ghci> let h x = x -3
--ghci> (composeList [f,g,h]) 5
--5

sumList :: [Int] -> Int
sumList [] = 0
sumList (x:xs) = x + sumList xs

--ghci> sumList [1,2,3,4]
--10

myMap :: (a -> b) -> [a] -> [b]
myMap _ [] = []
myMap f (x:xs) = f x : myMap f xs

--ghci> myMap (*2) [1,2,3]
--[2,4,6]

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter _ [] = []
myFilter f (x:xs)
    | f x = x : myFilter f xs
    | otherwise = myFilter f xs


--ghci> myFilter (\x -> x > 2) [1,2,3,4]
--[3,4]

myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ acc [] = acc
myFoldr f acc (x:xs) = f x (myFoldr f acc xs)

--ghci> myFoldr (+) 0 [1,2,3]
--6

data Arb = Leaf | Node Integer Arb Arb deriving (Show, Eq)


preorder :: (Integer -> a) -> Arb -> [a]
preorder _ Leaf = []
preorder f (Node x l r) =
    [f x] ++ preorder f l ++ preorder f r

--ghci> let t = Node 10 (Node 5 Leaf Leaf) (Node 20 (Node 15 Leaf Leaf) (Node 30 Leaf Leaf))
--ghci> preorder id t
--[10,5,20,15,30]

inorder :: (Integer -> a) -> Arb -> [a]
inorder _ Leaf = []
inorder f (Node x l r) =
    inorder f l ++ [f x] ++ inorder f r

--ghci> inorder id t
--[5,10,15,20,30]

postorder :: (Integer -> a) -> Arb -> [a]
postorder _ Leaf = []
postorder f (Node x l r) =
    postorder f l ++ postorder f r ++ [f x]


--ghci> postorder id t
--[5,15,30,20,10]

traverseTree :: (Arb -> [a] -> [a] -> [a]) -> (Integer -> a) -> Arb -> [a]
traverseTree _ _ Leaf = []
traverseTree strat f (Node x l r) =
    strat (Node x l r)
          (traverseTree strat f l)
          (traverseTree strat f r)


insert :: (a -> a -> Bool) -> a -> [a] -> [a]
insert _ x [] = [x]
insert cmp x (y:ys)
    | cmp x y = x : y : ys
    | otherwise = y : insert cmp x ys

sort :: (a -> a -> Bool) -> [a] -> [a]
sort _ [] = []
sort cmp (x:xs) = insert cmp x (sort cmp xs)

--ghci> sort (<) [5,2,8,1]
--[1,2,5,8]

data MyEither a b = MyLeft a | MyRight b deriving (Show, Eq)

--ghci> MyLeft "error"
--MyLeft "error"

data BST a = Empty | NodeBST a (BST a) (BST a)
    deriving (Show, Eq)


insertBST :: Ord a => a -> BST a -> BST a
insertBST x Empty = NodeBST x Empty Empty
insertBST x (NodeBST y l r)
    | x < y = NodeBST y (insertBST x l) r
    | x > y = NodeBST y l (insertBST x r)
    | otherwise = NodeBST y l r


search :: Eq a => a -> [a] -> Bool
search _ [] = False
search x (y:ys)
    | x == y = True
    | otherwise = search x ys

--ghci> search 3 [1,2,3,4]
--True
--ghci> search 10 [1,2,3]
--False

searchFold :: Eq a => a -> [a] -> Bool
searchFold x = foldr (\y acc -> (x == y) || acc) False    

--ghci> searchFold 3 [1,2,3,4]
--True
--ghci> searchFold 10 [1,2,3]
--False