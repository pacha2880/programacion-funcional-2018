-- definición de funciones
maxTwo a b = -- if a > b then a else b
  if a > b
  then a
  else b


-- combinación de funciones
maxThree a b c = maxTwo (maxTwo a b) c


-- sentencia if then else
calificarNota nota =
  if nota >= 51
  then "Aprobado"
  else "Reprobado"


-- sentencia case of
sgteVocal vocal =
  case vocal of
    "a" -> "e"
    "e" -> "i"
    "i" -> "o"
    "o" -> "u"
    "u" -> "a"
    _   -> "No se ha encontrado una coincidencia!"


-- distinción de casos (guardas)
maxThreeGuard a b c
  | a >= b && b >= c = a
  | a >= c && c >= b = a
  | b >= a && a >= c = b
  | b >= c && c >= a = b
  | otherwise = c


-- principio de currificación
multiply a b = a*b


-- sinónimos de tipos de datos
type Vector = [Float]

scale :: Float -> Vector -> Vector
scale scalar vector = map (\x -> scalar*x) vector


-- tipos de datos enumerados
data Day = MONDAY
         | TUESDAY
         | WEDNESDAY
         | THURSDAY
         | FRIDAY
         | SATURDAY
         | SUNDAY
         deriving (Show, Enum)


-- tipos de datos compuestos
data Shape = Circle Float
           | Triangle Float Float Float
           deriving (Show)


-- clases de tipos
--class Eq equiparable where
  --(==), (/=) :: equiparable -> equiparable -> Bool



data Person = Person String Int

instance Show Person where
  show (Person name _) = "My name is " ++ name
 
instance Eq Person where
  (==) (Person _ ageA) (Person _ ageB) = ageA == ageB
  (/=) (Person _ ageA) (Person _ ageB) = ageA /= ageB

instance Ord Person where
  (<) (Person _ ageA) (Person _ ageB) = ageA < ageB
  (<=) (Person _ ageA) (Person _ ageB) = ageA <= ageB
  (>) (Person _ ageA) (Person _ ageB) = ageA > ageB
  (>=) (Person _ ageA) (Person _ ageB) = ageA >= ageB
