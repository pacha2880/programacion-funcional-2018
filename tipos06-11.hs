--1) definir una funcion que reciba 2 numeros y devuelva el mayor.
--   si los numeros son iguales, que devuelva el mensaje "valores iguales"
--data Resp = Ok Int | Ok2 Bool | Ok3 Char | Inesperado String
data Resp a b = Ok a | Inesperado b
    deriving (Show,Eq,Ord)
mayor::Int -> Int -> Resp Int String
mayor x y | x>y = Ok x
          | y>x = Ok y
          | otherwise = Inesperado "Valores iguales"
--2) definir una funcion que reciba una nota y devuelva verdad si es de aprobacion 51-100
--   falso si es de reprobacion 0-50 y "nota invalida" en otro caso
type Nota = Int
aprobado::Nota->Resp Bool String
aprobado n | n > 50 && n < 101 = Ok True
           | n < 51 && n > -1 = Ok False
           | otherwise = Inesperado "nota invalida"
--3) definir una funcion que reciba una vocal y devuelva la siguiente.
--   si el caracter no es vocal, que devuelva el mensaje "no es vocal".(solo minusculas)
type Vocal = Char
sigVoc:: Vocal -> Resp Char String
sigVoc 'a' = Ok 'e'
sigVoc 'e' = Ok 'i'
sigVoc 'i' = Ok 'o'
sigVoc 'o' = Ok 'u'
sigVoc 'u' = Ok 'a'
sigVoc _ = Inesperado "no es vocal"


data Natural = Cero | Sgte Natural | Indefinido
    deriving Show
n3 = Sgte (Sgte (Sgte Cero))
n5 = Sgte (Sgte n3)
toEntero::Natural -> Int
toEntero Cero = 0
toEntero (Sgte n) = 1+(toEntero n)

--1) Int -> Natural
toNat::Int -> Natural
toNat 0 = Cero
toNat x = Sgte (toNat (x-1))
--2) suma
suma::Natural -> Natural -> Natural
suma Cero a = a
suma (Sgte a) b = suma a (Sgte b)
--3) resta
resta Cero _  = Cero
resta a Cero = a
resta (Sgte a) (Sgte b) = resta a b
--4) multiplicacion
mul Cero _ = Cero
mul (Sgte a) b = suma b (mul a b)
--5) potencia
pot Cero Cero = Indefinido
pot a Cero = Sgte Cero
pot a (Sgte b) = mul a (pot a b)
--6) (>)  esMayorDigamos
--7) (==)  esIgual
--8) definir un tipo de datos para modelar listas