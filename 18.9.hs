sumatoria:: [Int] -> Int
sumatoria = foldr (+) 0

mapa f xs = foldr ((:).f) [] xs

mapa1 g xs = foldr f a xs
 where
  a = []
  f e rs = (g e): rs

filtrar g xs = foldr f a xs
 where
  a = []
  f e rs = if(g e) then e: rs else rs
concatenar xs = foldr f a xs
 where
  a = []
  f e rs = e ++ rs
reverso xs = foldr f a xs
 where
  a = []
  f e rs = rs ++ [e] 


