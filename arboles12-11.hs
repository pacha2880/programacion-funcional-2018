import Data.Char
--definir un tipo de datos para modelar arboles de busqueda
--data ArbolBus = Hoja | Rama Int ArbolBus ArbolBus
a0 = Hoja
a1 = Rama 100 a2 a3
a2 = Rama 60 a4 a5
a3 = Rama 140 a6 a7
a4 = Rama 50 a0 a0
a5 = Rama 80 a0 a0
a6 = Rama 130 a8 a9
a7 = Rama 170 a10 a11
a8 = Rama 120 a0 a0
a9 = Rama 135 a0 a0
a10 = Rama 160 a0 a0
a11 = Rama 190 a0 a0
b1 =(Rama 100
      (Rama 60 
        (Rama 50 Hoja Hoja)
        (Rama 80 Hoja Hoja)
      )
      (Rama 140 
        (Rama 130 
           (Rama 120 Hoja Hoja)
           (Rama 135 Hoja Hoja)
        )
        (Rama 170
            (Rama 160 Hoja Hoja)
            (Rama 190 Hoja Hoja)
        )
      )
    )
b2 = Rama 3 (Rama 1 Hoja Hoja) (Rama 5 Hoja (Rama 23 Hoja Hoja))
b3 = (Rama 100 (Rama 60 Hoja b2) Hoja)
b4 = (Rama 14 Hoja 
              (Rama 22 Hoja 
                   (Rama 67 
                     (Rama 65 
                          (Rama 45 
                            (Rama 23 Hoja Hoja)
                            Hoja
                          ) 
                          Hoja
                     ) 
                     Hoja
                   )
              )
     )
b5 = Rama 100
       (Rama 60 Hoja (Rama 70 Hoja Hoja))
       (Rama 150 Hoja Hoja)
--data ArbolBus = Hoja | Rama Char ArbolBus ArbolBus
data ArbolBus a = Hoja | Rama a (ArbolBus a) (ArbolBus a)
   deriving (Show,Eq,Ord)
suma::(ArbolBus Integer) -> Integer
suma Hoja = 0
suma (Rama e ai ad) = e + (suma ai) + (suma ad)
--usando el tipo de arbol bus definir una funcion:
--1) Que reciba un arbol y devuelva la cantidad de hojas
--14-11
cantHojas::ArbolBus a-> Int
cantHojas Hoja = 1
cantHojas (Rama _ ai ad) = (cantHojas ai) + (cantHojas ad)

--2) Que reciba un arbol y devuelva el elemento mayor
mayor::Ord a => ArbolBus a -> a
mayor (Rama r _ Hoja) = r
mayor (Rama r ai ad) = mayor ad

--3) Que reciba un arbol y devuelva su profundidad (cantidad de niveles)
profundidad::ArbolBus a -> Int
profundidad Hoja = 0
profundidad (Rama r ai ad) = 1 + max (profundidad ai) (profundidad ad)

--4) Que reciba un arbol y devuelva sus elementos en una lista
preOrden:: ArbolBus a -> [a]
preOrden Hoja = []
preOrden (Rama r ai ad) = [r] ++ (preOrden ai) ++ (preOrden ad)

--5) Que reciba un arbol y devuelva sus elementos en una lista oredenada ascendentemente
inOrden:: ArbolBus a -> [a]
inOrden Hoja = []
inOrden (Rama r ai ad) = (inOrden ai) ++ [r] ++ (inOrden ad)

--6) Iden al anterior pero descendentemente
inOrdenInv:: ArbolBus a -> [a]
inOrdenInv Hoja = []
inOrdenInv (Rama r ai ad) = (inOrdenInv ad) ++ [r] ++ (inOrdenInv ai)

--6.5) Que inserte un elemento en un arbol de busqueda
insertar::Ord a => ArbolBus a -> a -> ArbolBus a
insertar Hoja e = Rama e Hoja Hoja
insertar (Rama r ai ad) e | e < r = Rama r (insertar ai e) ad
                          |otherwise = Rama r ai (insertar ad e)

--7) Que reciba una lista y devuelva un arbol con los elementos de la lista
listaTuArbol::Ord a => [a] -> ArbolBus a
listaTuArbol [] = Hoja
listaTuArbol (x:xs) = insertar (listaTuArbol xs) x

--8) Que reciba un arbol y devuelva verdad si este esta balanceado 
balanceado:: ArbolBus a -> Bool
balanceado Hoja = True
balanceado (Rama r ai ad) = abs((profundidad ai) - (profundidad ad)) < 2

--10) Una funcion que balancee un arbol de busqueda++
balancear::Ord a => ArbolBus a -> ArbolBus a
balancear Hoja = Hoja
balancear ar = listaTuArbolBal (preOrden ar)


listaTuArbolBal::Ord a => [a] -> ArbolBus a
listaTuArbolBal [] = Hoja
listaTuArbolBal (x:xs) = insertarBal (listaTuArbolBal xs) x

insertarBal:: Ord a => ArbolBus a -> a -> ArbolBus a
insertarBal Hoja val = Rama val Hoja Hoja
insertarBal (Rama r ai ad) val | val < r = bal (Rama r (insertarBal ai val) ad)
                               | otherwise = bal (Rama r ai (insertarBal ad val))

bal ar@(Rama r ai ad) | profundidad ai == 2 + profundidad ad = roti ar ai
                      | profundidad ad == 2 + profundidad ai = rotd ar ad
                      | otherwise = ar

roti (Rama r _ ad) (Rama r1 ai1 ad1) = Rama r1 ai1 (Rama r ad1 ad)
rotd (Rama r ai _) (Rama r1 ai1 ad1) = Rama r1 (Rama r ai ai1) ad1

--9) Una funcion que borre un elemento de un arbol de busqueda
borrar::Ord a => ArbolBus a -> a -> ArbolBus a
borrar Hoja e = Hoja
borrar ab@(Rama r ai ad) e | e < r = Rama r (borrar ai e) ad
                           | e > r = Rama r ai (borrar ad e)
                           | otherwise = borrarRaiz ab

--caso1
borrarRaiz (Rama r ai Hoja) = ai
--caso2
borrarRaiz (Rama r Hoja ad) = ad
--caso3
borrarRaiz (Rama r ai ad) = Rama mayMen nai ad
    where
        mayMen = mayor ai
        nai = borrar ai mayMen

--foldl aplicado a arboles
foldArbolBus h r Hoja = h
foldArbolBus h r (Rama x ai ad) = r x aim adm
    where
        aim = foldArbolBus h r ai
        adm = foldArbolBus h r ad

sumatoria a = foldArbolBus h r a 
    where 
        h = 0
        r e sai sad = e + sai + sad
productoria a = foldArbolBus h r a
    where
        h = 1
        r e pai pad =  e * pai * pad

--usando la funcion foldArbolBus definir una funcion:
--1) que reciba un arbol y devuelva la cantidad de hojas
cantHojasF:: ArbolBus a -> Int
cantHojasF a = foldArbolBus h r a
    where
        h = 1
        r _ cai cad = cai + cad
--2) que reciba un arbol y devuelva el elemento mayor
mayorF::ArbolBus Integer -> Integer
mayorF a = foldArbolBus h r a
    where
        h = 0
        r e mai mad = max e (max mai mad)
--3) que reciba un arbol y devuelva una lista con los elementos ordenados ascendentemente
inOrdenF::ArbolBus a -> [a]
inOrdenF a = foldArbolBus h r a
    where
        h = []
        r e iai iad = iai ++ [e] ++ iad
--4) igual al anterior pero que la lista este ordenada descendentemente
inOrdenInvF::ArbolBus a -> [a]
inOrdenInvF a = foldArbolBus h r a
    where 
        h = []
        r e iai iad = iad ++ [e] ++ iai
--5) que reciba un arbol y devuelva una cadena "arbol bonito"
--imprimir
foldAB h r Hoja = h
foldAB h r (Rama x ai ad) = r x aim adm
    where 
        aim = foldAB h r ai
        adm = foldAB h r ad

--imprimirA::ArbolBus a -> IO ()
--imprimirA a = putStr((arbolBonito a)++"\n")
--arbolBonito::ArbolBus a -> String
--arbolBonito a = foldAB h r a

--Usando foldAB definir
--1) 1 f pa obtener la sumatoria de los elementos
sumatoria1::ArbolBus Integer -> Integer
sumatoria1 a = foldAB h r a
    where
        h = 0
        r x aim adm = x + aim + adm
--2) "   "  "  "   "   cantidad de hojas
cantHojas1:: ArbolBus a -> Integer
cantHojas1 a = foldAB h r a
    where
        h = 1
        r x aim adm = aim + adm
--3) " "  que reciba un valor y devuelva True si este esta en el arbol
estaEn::Eq a => a -> ArbolBus a -> Bool
estaEn a ar = foldAB h r ar
    where 
        h = False
        r x aim adm = (x == a) || aim || adm
--4) 1 f pa insertar un valor en 1 arbol
primero (a,b) = a
insertarF::ArbolBus Integer -> Integer -> ArbolBus Integer
insertarF ar e = primero (insertarFF ar e)
insertarFF::ArbolBus Integer -> Integer -> (ArbolBus Integer, ArbolBus Integer)
insertarFF ar e = foldAB h r ar
    where
        h = (Rama e Hoja Hoja, Hoja)
        r x (aim,ai) (adm,ad) = if(e < x) then (Rama (x+2000) aim ad, Rama x ai ad) else (Rama (x+1000) ai adm, Rama x ai ad)
--1) Def unn tipo de datos para modelar arboles binarios que solo tengan hojas y las ramas sean puntitos
--data Arbol = Flor Int | Tallo Arbol Arbol generalizando...
data Arbol a = Flor a | Tallo (Arbol a) (Arbol a)
    deriving(Show,Ord,Eq)
f0 = Flor 1
f1 = Flor 20
f2 = Flor 12
f3 = Flor 2
f4 = Flor 6
f5 = Flor 4
f6 = Flor 3
f7 = Tallo f0 f8
f8 = Tallo f9 f10
f9 = Tallo f11 f1
f10 = Tallo f2 f12
f11 = Tallo f3 f4
f12 = Tallo f5 f6

foldArbol f t (Flor x) =  f x
foldArbol f t (Tallo ai ad) = t (foldArbol f t ai) (foldArbol f t ad)
--usarlo para definir f q
----1) cuente hojas
cuentaFlores::Arbol a -> Int
cuentaFlores (Flor _) = 1
cuentaFlores (Tallo ai ad) = (cuentaFlores ai) + (cuentaFlores ad)

cuentaFloresF a = foldArbol f t a
    where
        f _ = 1
        t cai cad = cai + cad
----2) encuentre mayor
mayorFlor::Ord a => Arbol a -> a
mayorFlor (Flor f) = f
mayorFlor (Tallo a b) =  max (mayorFlor a) (mayorFlor b)

mayorFlorF ar = foldArbol f t ar
    where
        f a = a
        t ai ad= max ai ad
----3) profundidad
profundidadFlor::Arbol a -> Int
profundidadFlor (Flor _)= 1
profundidadFlor (Tallo a b) = max (1 + profundidadFlor a) (1 + profundidadFlor b)

profundidadFlorF ar = foldArbol f t ar
    where 
        f _ = 1
        t ai ad = max (ai + 1) (ad + 1)

----4) devuelva los elementos en una lista
arbol2Lista::Arbol a -> [a]
arbol2Lista (Flor x) = [x]
arbol2Lista (Tallo ai ad) = (arbol2Lista ai) ++ (arbol2Lista ad) 

arbol2ListaF a = foldArbol f t a
    where
        f x = [x]
        t is ds = is++ds
----5) devuelva los elementos en una lista ordenada ascendentemente
a2LOrd (Flor x) = [x]
a2LOrd (Tallo ai ad) = fusionar (a2LOrd ai) (a2LOrd ad)

--con funcion de orden usar g `g`
fusionar [] xs = xs
fusionar ys [] = ys
fusionar (x:xs) (y:ys) | x < y = x:(fusionar xs (y:ys))
                       | otherwise = y:(fusionar (x:xs) ys)

a2LOrdF a = foldArbol f t a
    where
        f x = [x]
        t is ds = fusionar is ds
----6) que reciba una funcion y un arbol y transforme sus elementos de acuerdo a la funcion (mapArbol)
mapArbol::(a -> b) -> Arbol a -> Arbol b
mapArbol f (Flor a) = Flor (f a)
mapArbol f (Tallo a b) = Tallo (mapArbol f a) (mapArbol f b)

--mapArbolF::(a -> b) -> Arbol a -> Arbol b
mapArbolF fu ar = foldArbol f t ar
    where
        f a = Flor (fu a)
        t ai ad = (Tallo ai ad)
----7) que reciba dos arboles y devuelva verdad si son iguales
iguales::Eq a => Arbol a -> Arbol a -> Bool
iguales (Flor _) (Tallo _ _) = False
iguales (Tallo _ _) (Flor _) = False
iguales (Flor a) (Flor b) = a == b
iguales (Tallo a b) (Tallo a1 b1) = (iguales a a1) && (iguales b b1)

----8)fold
--2) Def tipo para modelar arboles n arios y se inventan funciones que se apliquen a ese arbol


