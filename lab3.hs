-- data MobileDeviceType = Smartphone
--                         | Tablet
--                         | Laptop


data Colors = Red 
            | Green 
            | Blue 
            | Black 
            | White
            deriving (Show)
                     
data MobileDeviceType = 
                Smartphone Colors
              | Tablet Colors
              | Laptop Colors Int String
              deriving (Show)

deviceColor :: MobileDeviceType -> Colors
deviceColor (Smartphone a) = a
deviceColor (Tablet a) = a
deviceColor (Laptop a _ _) = a


data Arb = Leaf | Node Integer Arb Arb
    deriving (Show, Eq)

minBST :: Arb -> Integer
minBST (Node x Leaf _) = x
minBST (Node _ left _) = minBST left

maxBST :: Arb -> Integer
maxBST (Node x _ Leaf) = x
maxBST (Node _ _ right) = maxBST right

isBST :: Arb -> Bool
isBST Leaf = True
isBST (Node x left right) =
    (left == Leaf || maxBST left < x) &&
    (right == Leaf || minBST right > x) &&
    isBST left &&
    isBST right

search :: Arb -> Integer -> Bool
search Leaf _ = False
search (Node x left right) val
    | val == x = True
    | val < x = search left val
    | otherwise = search right val

insert :: Arb -> Integer -> Arb
insert Leaf val = Node val Leaf Leaf
insert (Node x left right) val
    | val < x = Node x (insert left val) right
    | val > x = Node x left (insert right val)
    | otherwise = Node x left right

removeMax :: Arb -> Arb
removeMax (Node _ left Leaf) = left
removeMax (Node x left right) = Node x left (removeMax right)

remove :: Arb -> Integer -> Arb
remove Leaf _ = Leaf
remove (Node x left right) val
    | val < x = Node x (remove left val) right
    | val > x = Node x left (remove right val)
    | otherwise =
        if left == Leaf then right
        else if right == Leaf then left
        else Node (maxBST left) (removeMax left) right

preOrder :: Arb -> [Integer]
preOrder Leaf = []
preOrder (Node x left right) =
    [x] ++ preOrder left ++ preOrder right

inOrder :: Arb -> [Integer]
inOrder Leaf = []
inOrder (Node x left right) =
    inOrder left ++ [x] ++ inOrder right

postOrder :: Arb -> [Integer]
postOrder Leaf = []
postOrder (Node x left right) =
    postOrder left ++ postOrder right ++ [x]
