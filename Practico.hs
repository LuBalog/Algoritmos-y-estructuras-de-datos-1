-- Practico 0 --
-- 1 --

esCero :: Int -> Bool
esCero x = x == 0 
{-*Main> esCero 1
False
*Main> esCero 0
True-}
             
esPositivo :: Int -> Bool
esPositivo x = x >= 0    
{-*Main> esPositivo 6
True
*Main> esPositivo (-5)
False
-}

esVocal :: Char -> Bool
esVocal x = x == 'a' || x == 'e' || x == 'i' || x == 'o' || x == 'u'
{-*Main> esVocal 'l'
False
*Main> esVocal 'i'
True-}

valorAbsoluto :: Int -> Int 
valorAbsoluto x | x >= 0 = x
                | x < 0 = (-x)
                
{-   *Main> valorAbsoluto 5
5
*Main> valorAbsoluto (-5)
5
-}
             
-- 2 --

todosPositivos :: [Int] -> Bool
todosPositivos [] = True
todosPositivos (x:xs) = x >= 0 && todosPositivos xs 
{-*Main> todosPositivos [3,6,9]
True
*Main> todosPositivos [3,6,9,(-2)]
False-}

hayPares :: [Int] -> Bool
hayPares [] = False
hayPares (x:xs) = mod x 2 == 0 || hayPares xs
{-*Main> hayPares [2,6,4]
True
*Main> hayPares [2,6,5]
True
*Main> hayPares [5,9,5]
False
-}

paraTodo :: [Bool] -> Bool
paraTodo [] = True
paraTodo (x:xs) = x && paraTodo xs 
{-*Main> paraTodo [True, False]
False
*Main> paraTodo [True, True]
True
-}

existe :: [Bool] -> Bool 
existe [] = False
existe (x:xs) = x == True || existe xs
{-*Main> existe [True]
True
*Main> existe []
False
*Main> existe [False]
False
*Main> existe [False, True]
True
-}

-- 3 --

mayorCero :: [Int] -> Bool
mayorCero [] = True
mayorCero (x:xs) | x > 0 = True && mayorCero xs 
                 | x <= 0 = False && mayorCero xs
{-*Main> mayorCero [4,3,1]
True
*Main> mayorCero [4,3,(-4)]
False
-}
 
iguales :: [Int] -> Int -> Bool
iguales [] n = False
iguales (x:xs) n = x == n || iguales xs n
{-*Main> iguales [3,7,2] 3
True
*Main> iguales [3,7,2] 6
False-}

todosIguales :: [Int] -> Bool
todosIguales [] = True
todosIguales [x] = True
todosIguales (x:y:xs)  = x == y  && todosIguales (x:xs) 
{-*Main> todosIguales [3,7,2] 
False
*Main> todosIguales [3,3,3]
True
*Main> todosIguales [3,3]
True
-}

data Color = Rojo | Amarillo | Azul | Verde
 deriving    (Show , Eq)
data Forma = Triangulo | Cuadrado | Rombo | Circulo
 deriving    (Show , Eq)
type Figura = ( Forma , Color , Int )

tam :: Figura -> Int
tam (a,b,c) = c
{-*Main> tam (Circulo, Rojo, 4)
4
-}

todasRojas :: [Figura] -> Bool
todasRojas [] = True
todasRojas ((_, b, _):xs) = b == Rojo && todasRojas xs

{-*Main> todasRojas [(Circulo, Rojo, 4),(Triangulo, Azul, 5)]
False
*Main> todasRojas [(Circulo, Rojo, 4),(Triangulo, Rojo, 5)]
True-}

algunRombo :: [Figura] -> Bool
algunRombo [] = False
algunRombo ((a, _, _):xs) = a == Rombo || algunRombo xs
{-*Main> algunRombo 
*Main> algunRombo [(Circulo,Rojo,8)]
False
*Main> algunRombo [(Rombo,Rojo,8)]
True-}

--Practico 1 --

--1

sumTam :: [Figura] -> Int 
sumTam  [] = 0
sumTam (x:xs) = tam x + sumTam xs
{-*Main> sumTam []
0
*Main> sumTam [(Circulo, Rojo, 4),(Triangulo, Rojo, 5)]
9
-}

