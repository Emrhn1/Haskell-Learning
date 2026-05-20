import Data.List (insert)

minBySort :: Ord a => ([a] -> [a]) -> [a] -> a
minBySort sortFunc xs = head (sortFunc xs)

--ghci> minBySort quickSort [10, 5, 8, 1, 7]
--1

insertionSort :: Ord a => [a] -> [a]
insertionSort = foldr insert []

--ghci> minBySort selectionSort [44, 12, 99, 2]
--2

selectionSort :: Ord a => [a] -> [a]
selectionSort [] = []
selectionSort xs = let m = minimum xs
                   in m : selectionSort (filter (/= m) xs)

--ghci> selectionSort [32, 21, 68, 10]
--[10,21,32,68]

quickSort :: Ord a => [a] -> [a]
quickSort [] = []
quickSort (p:xs) = quickSort [x | x <- xs, x <= p] ++ [p] ++ quickSort [x | x <- xs, x > p]

--ghci> quickSort [5, 3, 8, 1, 2]
--[1,2,3,5,8]

mergeSort :: Ord a => [a] -> [a]
mergeSort [] = []
mergeSort [x] = [x]
mergeSort xs = merge (mergeSort left) (mergeSort right)
  where
    (left, right) = splitAt (length xs `div` 2) xs
    merge [] ys = ys
    merge xs [] = xs
    merge (x:l) (y:r)
      | x <= y    = x : merge l (y:r)
      | otherwise = y : merge (x:l) r

--ghci> mergeSort [38, 27, 43, 3, 9, 82, 10]
--[3,9,10,27,38,43,82]

maxBySort :: Ord a => ([a] -> [a]) -> [a] -> a
maxBySort sortFunc xs = last (sortFunc xs)

--ghci> maxBySort insertionSort [10, 5, 8, 1, 7]
--10

fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

--ghci> take 10 fibs
--[0,1,1,2,3,5,8,13,21,34]

primes :: [Integer]
primes = sieve [2..]
  where
    sieve (p:xs) = p : sieve [x | x <- xs, x `mod` p /= 0]

--ghci> take 10 primes
--[2,3,5,7,11,13,17,19,23,29]

isPrimeList :: [Bool]
isPrimeList = map isPrime [0..]
  where
    isPrime n
      | n < 2 = False
      | otherwise = all (\p -> n `mod` p /= 0) (takeWhile (\p -> p*p <= n) primes)

--ghci> take 20 isPrimeList
--[False,False,True,True,False,True,False,True,False,False,False,True,False,True,False,False,False,True,False,True]      