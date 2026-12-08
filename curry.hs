add ::(Num x) => x -> x -> x
add a b = a + b

multiply :: (Num x) => x -> x -> x
multiply a b = a * b

double = multiply 2

triple = multiply 3

compareToOneHundred = compare 100

quadruple x = multiply x 4

applyTwice :: (a -> a) -> a -> a
applyTwice f x = f (f x)

multiplyThree x y z = x * y * z
