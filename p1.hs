myLast :: [a] -> a
myLast [x] = x
myLast (_:xs) = myLast xs

myButLast :: [a] -> a
myButLast [] = error "Not enough elements"
myButLast [x] = error "Not enough elements"
myButLast [x, y] = x
myButLast (_:xs) = myButLast xs

elementAt :: [a] -> Int -> a
elementAt [] _ = error "Not enough elements"
elementAt (x:_) 0 = x
elementAt (_:xs) n = elementAt xs (n - 1)

myLength :: [a] -> Int
myLength [] = 0
myLength (_:xs) = myLength xs + 1

myReverse :: [a] -> [a]
myReverse [] = []
myReverse (x:xs) = myReverse xs ++ [x]

myReverse' :: [a] -> [a]
myReverse' = foldl (flip (:)) []

isPalindrome :: Eq a => [a] -> Bool
isPalindrome [] = True
isPalindrome [_] = True
isPalindrome (x:xs) = (x == last xs) && isPalindrome (init xs)

compress :: Eq a => [a] -> [a]
compress [] = []
compress [x] = [x]
compress (x:y:xs)
 | x == y = compress (x:xs)
 | otherwise = x : compress (y:xs)

compress' :: Eq a => [a] -> [a]
compress' = foldr (\x xs -> if null xs || x /= head xs then x:xs else xs) []

pack :: Eq a => [a] -> [[a]]
pack = foldr
     (\x xs -> if null xs
                  || head (head xs) /= x
                    then [x]:xs
                    else (x : head xs) : tail xs)
     []

pack' :: Eq a => [a] -> [[a]]
pack' [] = []
pack' (x:xs) = (x:top) : pack' rest
               where (top, rest) = span (==x) xs

encode :: Eq a => [a] -> [(Int, a)]
encode = map (\ys -> (length ys, head ys)) . pack

dupli :: [a] -> [a]
dupli = foldr (\x xs -> x:x:xs) []

dupli' :: [a] -> [a]
dupli' = concatMap (replicate 2)

repli :: [a] -> Int -> [a]
repli xs n = concatMap (replicate n) xs

repli' :: Int -> [a] -> [a]
repli' = concatMap . replicate

dropEvery :: Int -> [a] -> [a]
dropEvery _ [] = []
dropEvery n xs =
  let (keep, rest) = splitAt (n - 1) xs
  in keep ++ dropEvery n (drop 1 rest)

split :: Int -> [a] -> ([a], [a])
split _ [] = ([], [])
split 0 xs = ([], xs)
split n (x:xs) = (x:start, rest) where (start, rest) = split (n-1) xs

slice :: Int -> Int -> [a] -> [a]
slice start end | start >= 0 = take (end - start + 1) . drop (start - 1)

rotate :: Int -> [a] -> [a]
rotate n xs = end ++ start
  where (start, end) = splitAt (if n>=0 then n else length xs + n) xs

removeAt :: Int -> [a] -> (a, [a])
removeAt n xs | n >= 0 && n < length xs = (
  head rest,
  start ++ tail rest)
  where (start, rest) = splitAt n xs

insertAt :: a -> [a] -> Int -> [a]
insertAt x xs n = start ++ x:rest
  where (start, rest) = splitAt (n - 1) xs

range :: Int -> Int -> [Int]
range start last
  | start > last = []
  | otherwise = start:(range (start + 1) last)

combinations :: Int -> [a] -> [[a]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations k xs = concatMap
  (\rest -> map (\comb -> (head rest):comb) (combinations (k - 1) (tail rest)))
  (take (length xs) (iterate tail xs))

group :: [Int] -> [a] -> [[a]]
group [] _ = []
group sizes xs = concatMap (\size -> combinations size xs) sizes
