fibonacci :: (Integral x) => x -> x
fibonacci 0 = 0
fibonacci 1 = 1
fibonacci x = fibonacci ( x-1 ) + fibonacci ( x-2 )

maximum' :: (Ord a) => [a] -> a
maximum' [] = error "empty list"
maximum' [x] = x
maximum' (x:xs)
 | x > maxTail = x
 | otherwise = maxTail
 where maxTail = maximum' xs

ntimes :: (Num c, Ord c) => c -> a -> [a]
ntimes n x
    | n <= 0 = []
    | otherwise = x:(ntimes (n-1) x)

took :: (Num i, Ord i) => i -> [a] -> [a]
took n _
    | n <= 0 = []
took _ [] = []
took n (x:xs) = x:(took (n-1) xs)

reversey :: [a] -> [a]
reversey [] = []
reversey (x:xs) = (reversey xs) ++ [x]

sortsort :: (Ord a) => [a] -> [a]
sortsort [] = []
sortsort (x:xs) =
 let lt = sortsort [a | a <- xs, a <= x]
     gt = sortsort [a | a <- xs, a > x]
 in lt ++ [x] ++ gt

merge :: Ord a=> [a] -> [a] -> [a]
merge xs [] = xs
merge [] ys = ys
merge (x: xs) (y: ys)
    | x <= y = x : merge xs (y:ys)
    | otherwise = y : merge (x:xs) ys

halve :: [a] -> ([a], [a])
halve xs = (take half xs, drop half xs)
    where half = length xs `div` 2

mergesort :: (Ord a) => [a] -> [a]
mergesort [] = []
mergesort [x] = [x]
mergesort xs = merge (mergesort (fst halves)) (mergesort (snd halves))
    where halves = halve xs
