
-- Ejercicio 1: 

esMultiploDeTres :: Int -> Bool 
esMultiploDeTres numero =  mod numero 3 == 0

--Ejercicio 2: 
esMultiploDe :: Int -> Int -> Bool 
esMultiploDe numero1 numero2 = mod numero1 numero2 ==0 

--Ejercicio 3: Medio chanta la forma 
cuboDe :: Int -> Int 
cuboDe numero1 = numero1 * numero1 * numero1 

--Ejercicio 4: 
area :: Int -> Int -> Int 
area base altura = base * altura

--Ejercicio 5: 
esBisiesto :: Int -> Bool
esBisiesto anio  | esMultiploDe anio 400 = True
                 | esMultiploDe anio 4 && mod anio 100 /= 0 = True
                 | otherwise = False

--Ejercicio 6: 
celsiusToFahr :: Float -> Float 
celsiusToFahr temperaturaEnCelsius = (temperaturaEnCelsius * 1.8) + 32

--Ejercicio 7: 
fahrToCelsius :: Float -> Float 
fahrToCelsius temperaturaEnFahr = (temperaturaEnFahr - 32) * (5/9)

--Ejercicio 8: 
haceFrioF :: Float -> Bool 
haceFrioF temperaturaEnFahr | fahrToCelsius temperaturaEnFahr < 8 = True 
                            | otherwise = False 

--Ejercicio 9:
mcm :: Int -> Int -> Int 
mcm numero1 numero2 = (numero1 * numero2) `div` gcd numero1 numero2

--Ejercicio 10: 

-- a) 

dispersion :: Int -> Int -> Int -> Int 
dispersion temperatura1 temperatura2 temperatura3 =  max (max temperatura1 temperatura2) temperatura3 - min( min temperatura1 temperatura2) temperatura3

--b) 

diasParejos :: Int -> Int -> Int -> Bool 
diasParejos temperatura1 temperatura2 temperatura3 = dispersion temperatura1 temperatura2 temperatura3 < 30 

diasLocos :: Int -> Int -> Int -> Bool 
diasLocos  temperatura1 temperatura2 temperatura3 = dispersion temperatura1 temperatura2 temperatura3 > 100 

diasNormales :: Int -> Int -> Int -> Bool 

diasNormales temperatura1 temperatura2 temperatura3 | diasParejos temperatura1 temperatura2 temperatura3 = False
                                                    | diasLocos  temperatura1 temperatura2 temperatura3 = False 
                                                    | otherwise = True                                             

