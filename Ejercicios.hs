module Ejercicicos where 

--Ejercicio 1
resto :: Int -> Int -> Int

resto a b 
 |a < b = a
 |otherwise = resto(a - b) b 
--Ejercicio 2
sumatorio :: Int -> Int -> Int 

sumatorio a b 
 |a > b = 0 
 |otherwise = a + sumatorio(a+1) b

--Ejercicio 3 
reverso :: [a] -> [a] 
reverso [] = []
reverso (x:xs) = reverso xs ++ [x]

--Ejercicios 4
divisible :: Int -> Int -> Bool

divisible a b 
 |mod a b == 0 = True 
 |otherwise = False

--Ejercicio 5
divisores :: Int -> [Int]

divisores a = [x|x <- [2..a-1],mod a x == 0]

--Ejercicio 6
primos :: Int -> [Int]

primos a = [x| x <- [2..a-1],divisoresRaiz x == []]
 where 
 divisoresRaiz x = [y| y <- [2..raiz x], divisible x y]
 raiz x= truncate (sqrt (fromIntegral x))
 
--Ejercicio 7
decBin :: Int -> [Int]

decBin a 
 |a < 0 = error "No se pueden numeros negativos"
 |a == 0 = [0]
 |a == 1 = [1]
 |otherwise = decBin (div a 2) ++ [mod a 2]
 
--Ejercicio 8
binDec :: [Int] -> Int

binDec [] = 0
binDec (x:xs)
 |x/=0 && x/=1 = error "Binario no valido"
 |otherwise = (x * 2^length xs) + binDec xs 

--Ejercicio 9
sinRep :: Eq a => [a] -> [a]

sinRep [] = []
sinRep (x:xs)
 |filter (==x) xs /= [] = sinRep xs
 |otherwise = x : sinRep xs 
