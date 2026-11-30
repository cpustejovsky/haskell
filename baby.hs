factorial 0 = 1
factorial n = n * factorial(n-1)

doubleMe x = x * 2
doubleUs x y = doubleMe x + doubleMe y

doubleLargeNum x = if x < 100 then x else doubleMe x

conanO'Brien = "It's a-me, Conan O'Brien!"
boom = "BOOM!"
bang = "BANG!"

boomBangs xs = [ if x `mod` 2 /= 0 then boom else bang | x <- xs]

multiplyLists xs ys = [ x*y | x <- xs, y <- ys]

-- takes three lengths of a triangle and filters for right triangles
rightTriangles :: (Num x, Eq x) => [(x,x,x)] -> [(x,x,x)]
rightTriangles ts = [(a,b,c) | (a,b,c) <- ts, a^2 + b^2 == c^2]
-- takes three lengths of a triangle and filters for equilateral triangles
equalTriangles :: (Ord x) => [(x,x,x)] -> [(x,x,x)]
equalTriangles ts = [(a,b,c) | (a,b,c) <- ts, a == b && b == c]
