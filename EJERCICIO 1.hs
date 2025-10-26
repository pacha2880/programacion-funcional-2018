--devolver area
f1 l = l * l
--devolver area y perimetro
f2 b a = (a * b, 2 * a + 2 * b)
--verdadero si el primero es mayor
f4 a b = a > b
--multiplo de 2
f5 a = (mod a 2) == 0
--multiplo de 6
f6 a = (mod a 6) == 0
--elevar al cubo
f7 a = a ^ 3 
--Devolver las potencias 4,8,10,32
f8 a = [a ^ 4, a ^ 8 , a ^ 10 , a ^ 32]
--verdadero de acuerdo a funcionde orden 
--ej: (\x -> \y -> x < 2 * y) 7 4
f9 f a b = f a b