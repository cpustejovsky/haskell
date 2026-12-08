lucky :: (Integral a, Show a) => a -> String  
lucky x
    | x `mod` luckyNum == 0 = "lucky multiple of " ++ show luckyNum
    where 
        luckyNum = 7

sayMe :: (Integral a) => a -> String  
sayMe 1 = "One!"  
sayMe 2 = "Two!"  
sayMe 3 = "Three!"  
sayMe 4 = "Four!"  
sayMe 5 = "Five!"  
sayMe x = "Not between 1 and 5"



factorial :: (Integral a) => a -> a  
factorial 0 = 1  
factorial n = n * factorial (n - 1)  

addVectors :: (Num a) => (a,a) -> (a,a) -> (a,a)
addVectors (x1,y1) (x2,y2) = (x1+x2, y1+y2)

-- funcs for triple tuples
first :: (a, b, c) -> a  
first (x, _, _) = x  
  
second :: (a, b, c) -> b  
second (_, y, _) = y  
  
third :: (a, b, c) -> c  
third (_, _, z) = z  

head' :: [a] -> a  
head' [] = error "Can't call head on an empty list, dummy!"  
head' (x:_) = x  

-- recursive length funtion
length' :: (Num b) => [a] -> b
-- base case
length' [] = 0
-- recursive case
length' (_:xs) = 1 + length' xs

capital :: String -> String  
capital "" = "Empty string, whoops!"  
capital all@(x:xs) = "The first letter of " ++ all ++ " is " ++ [x]  

max' :: (Ord a) => a -> a -> a
max' a b | a > b = a  | otherwise = b

densityTell :: (RealFloat a) => a -> a -> String  
densityTell mass volume  
    | density > 9000 = "It's over 9000!"
    | density < 1.2 = "Wow! You're going for a ride in the sky!"  
    | density <= 1000.0 = "Have fun swimming, but watch out for sharks!"  
    | otherwise   = "If it's sink or swim, you're going to sink."
    where 
    density = mass / volume
    air = 1.2
    water = 1000

cylinder :: (RealFloat a) => a -> a -> a  
cylinder r h = 
    let sideArea = 2 * pi * r * h  
        topArea = pi * r ^2  
    in  sideArea + 2 * topArea  
-- how to do it with a where
-- cylinder r h = sideArea + 2 * topArea
--     where sideArea = 2 * pi * r * h  
--           topArea = pi * r ^2  

calcFloatingDensities :: (RealFloat a) => [(a, a)] -> [a]  
calcFloatingDensities xs = [density | (m, v) <- xs, let density = m / v, density < 1.2]  

describeList :: [a] -> String  
describeList xs = "The list is " ++ case xs of [] -> "empty."  
                                               [x] -> "a singleton list."  
                                               xs -> "a longer list."
