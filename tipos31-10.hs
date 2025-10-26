--1) Definir un tipo de datos para modelar los 7 dias de la semana. uralo para definir
--   a) Una f que reciba un dia y devuelva True si es laboral, False en otro caso
--   b) Una f que reciba un dia y devuelva el dia siguiente
--   c) Una f que reciba un dia d y un numero entero n y devuelva el dia que
--      resulta de sumar n a d
data Dia = Lunes | Martes | Miercoles | Jueves | Viernes | Sabado | Domingo
    deriving (Show,Eq,Ord)
--Eq ==,!=   Ord >, >=, <= Segun el orden que pusiste Lunes < Martes, Martes < Domingo
queDia::Int -> Dia
queDia x = case x of
    0 -> Domingo
    1 -> Lunes
    2 -> Martes
    3 -> Miercoles
    4 -> Jueves
    5 -> Viernes
    6 -> Sabado
queNum::Dia -> Int
queNum x = case x of
    Domingo -> 0
    Lunes -> 1
    Martes -> 2
    Miercoles -> 3
    Jueves -> 4
    Viernes -> 5
    Sabado -> 6
laboral::Dia -> Bool
laboral d = case d of
    Domingo -> False
    Sabado -> True
    otherwise -> True
laboral1 d = d/=Domingo && d/=Sabado
diaSgte::Dia -> Dia
diaSgte d = queDia (((queNum d)+1)`mod`7)
incDias::Dia -> Int -> Dia
incDias d n = queDia (((queNum d)+1)`mod`7)
--2) Definir una funcion que reciba una nota y devuelva aprobado o reprobado segun el caso.
--   La nota puede ser de pregrago, en cuyo caso sera un numero entre 0 y 100 (>50 aprueba)
--   o de postgrado, en cuyo caso la nota puede ser A, B, C o D se reprueba con D
--data Nota = Int | A | B | C | D
--aprobado x = case x of
--    Int -> if(x>50) then "aprobado" else "reprobado"
--    D ->  "reprobado"
--    otherwise -> "aprobado"
--data Nota = Cero | Uno | .... | Cien | A | B | C | D         :(
data Nota = Pregrado Int | D | C | B | A
    deriving (Show,Eq,Ord)
--70::Int (Pregrado 70)::Nota  Pregrado::Int -> Nota
--'A'::Char (Postgrado 'A')::Nota Postgrado:: Char -> Nota
evalua::Nota -> String
evalua x = case x of
    Pregrado x -> if(x  > 50) then "aprobado" else "reprobado"
    D -> "reprobado"
    otherwise -> "aprobado"  
--3) Usando el tipo nota definir una funcion que reciba 2 nota y devuelva la mayor.
--   Asumir que cualquier nota de postgrado es mayor a todas las de pregrado
--4) Definir una funcion que reciba una lista de notas y devuelva la mayor
--5) Definir una funcion que reciba una lista de notas y devuelva un par
--   con la cantidad de notas de pregrado y la cantidad de notas de postgrado
--6) Definir una funcion que reciba una lista de notas y devuelva 
--   la lista ordenada ascendentemente
--7) Inventar un tipo de datos compuesto que modele la situacion que usted desee.
--   Demostrar su aplicacion con tres funciones que trabajen sobre el mismo
mayor::Nota -> Nota -> Nota
mayor a b = if(a>b) then a else b

mamayor::[Nota] -> Nota
mamayor [x] = x
mamayor (x:y:xs) = if(x>y) then mamayor (x:xs) else mamayor (y:xs) 

can::[Nota] -> (Int,Int)
can [] = (0,0)
can (x:xs) = case x of 
    Pregrado x -> sumar (1,0) (can xs)
    otherwise -> sumar (0,1) (can xs)
sumar (a,b) (c,d) = (a+c,b+d)

ordNota::[Nota] -> [Nota]

burbuja [] = [] 
burbuja ds = bur ds ds
bur ds [x] = ds
bur (ds) (x:xs) = bur (it ds) xs
it (d:f:ds) = if(d>f) then (f:(it (d:ds))) else (d:(it (f:ds))) 
it ds = ds

ordNota xs = burbuja xs

--tipo de datos mascota,  una mascota es un animal, se conoce su peso,
--el animal puede ser perro, gato o loro
--1) dada una lista de mascotas devolver la lista ordenada por peso ascendentemente
--2) dada una lista de mascotas devolver la cantidad de perros, gatos y loros en una tupla
--2) dada una lista de mascotas devolver 3 listas (perros, gatos, loros) ordenadas por peso
--ascendentemente

data Animal = Perro | Gato | Loro
   deriving (Show,Eq,Ord)
type Peso = Int
type Nombre = String
type Mascota = (Peso, Animal, Nombre)

ordenMas::[Mascota] -> [Mascota]
ordenMas xs = burbuja xs

cantMas::[Mascota] -> (Int,Int,Int)

sumar3 (a,b,c) (d,e,f) = (a+d,b+e,c+f)
cantMas [] = (0,0,0)
cantMas (x:xs) = case x of
    (_,Perro,_) -> sumar3 (1,0,0) (cantMas xs)
    (_,Gato,_) -> sumar3 (0,1,0) (cantMas xs)
    (_,Loro,_) -> sumar3 (0,0,1) (cantMas xs)

ordDifMas::[Mascota] -> ([Mascota],[Mascota],[Mascota])
ordDifMas [] = ([],[],[])
ordDifMas xs = (burbuja (perros xs), burbuja (gatos xs), burbuja (loros xs))
perros [] = []
perros ((a,p,b):ps) = case p of
    Perro -> (a,p,b):(perros ps)
    otherwise -> perros ps
gatos [] = []
gatos ((a,g,b):gs) = case g of
    Gato -> (a,g,b):(gatos gs)
    otherwise -> gatos gs
loros [] = []
loros ((a,l,b):ls) = case l of
    Loro -> (a,l,b):(loros ls)
    otherwise -> loros ls
