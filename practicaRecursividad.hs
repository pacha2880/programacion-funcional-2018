-- 
--1.-Implementar Recursivamente todos los 
--ejercicios de la practica de funciones estandar
--2.-Ordenar 1 lista por
--	a)Seleccion direcra
selDirecta ds = selDir [] ds
selDir os [] = os
selDir os ds = selDir (os++[men]) (borrar men ds)
    where 
        men = menor ds
        menor [x] = x
        menor (x:y:xs) | x<y = menor (x:xs)
                       | otherwise = menor (y:xs)
        borrar e (x:xs) | e == x = xs
                        | otherwise = x:(borrar e xs)
--	b)Insercion directa
inDirecta ds = inDir [] ds
inDir os [] = os
inDir os (d:ds) = inDir(ins os d) ds
ins [] e = [e]
ins (o:os) e = if(e<=o) then (e:o:os) else (o:(ins os e))
--	c)Quick sort
--  d)intercambio directo(BURBUJA)
burbuja [] = [] 
burbuja ds = bur ds ds
bur ds [x] = ds
bur (ds) (x:xs) = bur (it ds) xs
it (d:f:ds) = if(d>f) then (f:(it (d:ds))) else (d:(it (f:ds))) 
it ds = ds
--3.-Fusionar 2 listas ordenadas
--4.-Multiplicar 2 matrices
--evalua::Int -> String
type Nota = Int
type EvaluacionLiteral = String 
evalua::Nota -> EvaluacionLiteral
evalua n = if n>50 then "Aprobado" else "Reprobado"
type Matriz a = [[a]]
type Diagonal a = [a]
--Definir una funcion una matriz y devuelva la diagonal principal
--diagPrin:: [[Int]] -> [Int]
diagPrin::Matriz a -> Diagonal a
diagPrin mss = diag mss 0
diag [] _ = []
diag (fs:fss) n = (fs!!n):(diag fss (n+1))
m1 = [[1,2,3],[4,5,6],[3,4,5]]

sumaFila1::Matriz Integer -> Integer
sumaFila1 (fs:fss) = sum fs

data EstadoCivil = Soltero | Casado | Viudo
    deriving Show
esEstadoDisponible:: EstadoCivil -> Bool
esEstadoDisponible Casado = False
esEstadoDisponible _ = True
--Def una funcion que resiba una persona y la case
type Nombre = String
type Persona = (Nombre,EstadoCivil)
casar:: Persona -> Persona
casar (n,e) = (n,Casado)
--Def una funcion que reciba una lista de personas y devuelva 
--las disponibles para matrimonio
estaDisponible::Persona -> Bool
estaDisponible (_,e) = esEstadoDisponible e
buscarDisponibles::[Persona] -> [Persona]
buscarDisponibles [] = []
buscarDisponibles (p:ps)
    | estaDisponible p = p:(buscarDisponibles ps)
    | otherwise = buscarDisponibles ps
