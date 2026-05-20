data Tree a = Empty | Node a (Tree a) (Tree a) deriving Show
data Crumb a = LeftCrumb a (Tree a) (Tree a) | RightCrumb a (Tree a) (Tree a) deriving Show
type Zipper a = (Tree a, [Crumb a])

goLeft :: Zipper a -> Maybe (Zipper a)
goLeft (Node x l r, crumbs) = Just (l, LeftCrumb x Empty r : crumbs)
goLeft (Empty, _) = Nothing

--ghci> goLeft (Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty), [])
--Just (Node 2 Empty Empty, [LeftCrumb 1 Empty (Node 3 Empty Empty)])

goRight :: Zipper a -> Maybe (Zipper a)
goRight (Node x l r, crumbs) = Just (r, RightCrumb x l Empty : crumbs)
goRight (Empty, _) = Nothing

--ghci> goRight (Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty), [])
--Just (Node 3 Empty Empty, [RightCrumb 1 (Node 2 Empty Empty) Empty])

goUp :: Zipper a -> Maybe (Zipper a)
goUp (t, LeftCrumb x _ r : crumbs) = Just (Node x t r, crumbs)
goUp (t, RightCrumb x l _ : crumbs) = Just (Node x l t, crumbs)
goUp (t, []) = Nothing

--ghci> goUp (Node 2 Empty Empty, [LeftCrumb 1 Empty (Node 3 Empty Empty)])
--Just (Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty), [])

change :: a -> Zipper a -> Maybe (Zipper a)
change x (Node _ l r, bs) = Just (Node x l r, bs)
change _ (Empty, _) = Nothing

--ghci> change 10 (Node 2 Empty Empty, [LeftCrumb 1 Empty (Node 3 Empty Empty)])
--Just (Node 10 Empty Empty, [LeftCrumb 1 Empty (Node 3 Empty Empty)])

exampleTree = Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty)
testBinary = return (exampleTree, []) >>= goLeft >>= change 10 >>= goUp

--ghci> testBinary
--Just (Node 1 (Node 10 Empty Empty) (Node 3 Empty Empty), [])


type ListZipper a = ([a], [a]) 

goFwd :: ListZipper a -> Maybe (ListZipper a)
goFwd (x:xs, bs) = Just (xs, x:bs)
goFwd ([], _) = Nothing

--ghci> goFwd ([1,2,3], [])
--Just ([2,3], [1])

goBwd :: ListZipper a -> Maybe (ListZipper a)
goBwd (xs, b:bs) = Just (b:xs, bs)
goBwd (_, []) = Nothing

--ghci> goBwd ([2,3], [1])
--Just ([1,2,3], [])

changeList :: a -> ListZipper a -> Maybe (ListZipper a)
changeList x (_:xs, bs) = Just (x:xs, bs)
changeList _ ([], _) = Nothing

--ghci> changeList 99 ([2,3], [1])
--Just ([99,3], [1])

testList = return ([1,2,3,4], []) >>= goFwd >>= goFwd >>= changeList 99 >>= goBwd

--ghci> testList
--Just ([1,99,3,4], [])

data TreeG = NodeG Int [TreeG] deriving (Show, Eq)

data CrumbG = CrumbG Int [TreeG] [TreeG] deriving (Show, Eq)

type ZipperG = (TreeG, [CrumbG])

goDown :: ZipperG -> Maybe (ZipperG)
goDown (NodeG x (c:cs), bs) = Just (c, CrumbG x [] cs : bs)
goDown (NodeG _ [], _) = Nothing

--ghci> goDown (NodeG 1 [NodeG 2 [], NodeG 3 []], [])
--Just (NodeG 2 [], [CrumbG 1 [] [NodeG 3 []]])

goRightG :: ZipperG -> Maybe (ZipperG)
goRightG (t, CrumbG x lefts (r:rights) : bs) = Just (r, CrumbG x (t:lefts) rights : bs)
goRightG _ = Nothing

--ghci> goRightG (NodeG 2 [], [CrumbG 1 [] [NodeG 3 []]])
--Just (NodeG 3 [], [CrumbG 1 [NodeG 2 []] []])

goUpG :: ZipperG -> Maybe (ZipperG)
goUpG (t, CrumbG x lefts rights : bs) = 
    Just (NodeG x (reverse lefts ++ [t] ++ rights), bs)
goUpG (_, []) = Nothing

--ghci> goUpG (NodeG 2 [], [CrumbG 1 [] [NodeG 3 []]])
--Just (NodeG 1 [NodeG 2 [], NodeG 3 []], [])

changeG :: Int -> ZipperG -> Maybe (ZipperG)
changeG val (NodeG _ children, bs) = Just (NodeG val children, bs)

--ghci> changeG 99 (NodeG 2 [], [CrumbG 1 [] [NodeG 3 []]])
--Just (NodeG 99 [], [CrumbG 1 [] [NodeG 3 []]])