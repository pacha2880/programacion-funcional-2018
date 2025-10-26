
data EstadoCivil = Soltero | Casado | Viudo
    deriving Show
esEstadoDisponible:: EstadoCivil -> Bool
esEstadoDisponible Casado = False
esEstadoDisponible _ = True
--Def una funcion que resiba una persona y la case
type Nombre = String
--  type Persona = (Nombre,EstadoCivil)
casar:: Persona -> Persona
casar (n,e,s,f) = (n,Casado,s,f)
--Def una funcion que reciba una lista de personas y devuelva 
--las disponibles para matrimonio
estaDisponible::Persona -> Bool
estaDisponible (_,e,_,_) = esEstadoDisponible e
buscarDisponibles::[Persona] -> [Persona]
buscarDisponibles [] = []
buscarDisponibles (p:ps)
    | estaDisponible p = p:(buscarDisponibles ps)
    | otherwise = buscarDisponibles ps

--Definir un tipo de datos para modelar sexo femenino o masculino
--Definir un tipo sinonimo Persona(NOmbre,EstadoCivil,Sexo)
--Usar tipos para
--1) Def 1 f que reciba dos personas y devuelva si se pueden casar en Bolivia
--2) Def 1 f que reciba 2 personas y las case, devolver pareja con nuevo estado
--3) Def 1 f que reciba una lista de personas y devuelva 
--   todas las posibilidades de matrimonio
--4) Incorporar al tipo persona la fecha de nacimiento, corregir las funciones
--   tomando en cuenta que solo se pueden casar los mayores de 18
type Dia = Int
type Mes = Int
type Anio = Int
type Fecha = (Dia,Mes,Anio)
data Sexo = Masculino | Femenino
    deriving Show
type FechaNacimiento = Fecha
type Persona = (Nombre,EstadoCivil,Sexo,FechaNacimiento)
--1)
now = (30,10,2010)
cumplio (d1,m1,_) (d2,m2,_) 
   | m1<m2 = 0
   | m1>m2 = -1
   | d1<=d2 = 0
   | otherwise = -1
mayor f1@(d,m,a) = ((cumplio f1 now) + 2018-a) >= 18
legal::Persona->Persona->Bool
legal (n1,e1,Masculino,f1) (n2,e2,Femenino,f2) =  (esEstadoDisponible  e1) && (esEstadoDisponible e2) && (mayor f1) && (mayor f2)
legal (n1,e1,Femenino,f1) (n2,e2,Masculino,f2) =  (esEstadoDisponible  e1) && (esEstadoDisponible e2) && (mayor f1) && (mayor f2)
legal a b = False
--2)
matri::Persona->Persona->(Persona,Persona)
matri a b = if(legal a b) then (casar a, casar b) else (a,b)

posi::[Persona] -> [(Persona,Persona)]
posi [] = []
posi (p:ps) = (puede p ps)++(posi ps)
puede _ [] = []
puede p (x:xs) = if(legal p x) then (p,x):(puede p xs) else puede p xs
