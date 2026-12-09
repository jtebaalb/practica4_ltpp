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

