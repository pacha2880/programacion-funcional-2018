headr (x:xs) = x

tailr (x:xs) = xs

lastr [x] = x
lastr (x:xs) = lastr xs

initr [x] = []
initr (x:xs) = x:(initr xs)

lengthr [] = 0
lengthr (x:xs) = 1 + length xs

taker n [] = []
taker 0 _ = []
taker n (x:xs) = x:(taker (n-1) xs)

dropr n [] = []
dropr 0 xs = xs
dropr n (x:xs) = dropr (n-1) xs  

zipr [] _ = []
zipr _ [] = []
zipr (x:xs) (y:ys) = (x,y):(zip xs ys)

reverser [] = []
reverser (x:xs) = (reverser xs) `mmr` [x]

mapr f [] = []
mapr f (x:xs) = (f x):(mapr f xs)

filterr f [] = []
filterr f (x:xs) = (if(f x) then x:(filterr f xs) else (filterr f xs)) 

takeWhiler f [] = []
takeWhiler f (x:xs) = if(f x) then (x:(takeWhiler f xs)) else []

dropWhiler f [] = []
dropWhiler f (x:xs) = if(f x) then (dropWhiler f xs) else xs

zipWithr f [] _ = []
zipWithr f _ [] = []
zipWithr f (x:xs) (y:ys) = (f x s):(zipWithr f xs ys)

mmr [] ys = ys
mmr (x:xs) ys = x:(mmr xs ys) 

qui [] y = [];
qui (x:xs) y = if(y == x) then xs else (x:(qui xs y))
rrr xs []  = xs
rrr xs (y:ys) = rrr (qui xs y) ys  

foldrr f a [] = a
foldrr f a (x:xs) = f x (foldrr f a xs)

foldlr f a [] = a
foldlr f a (x:xs) = foldlr f (f a x) xs 