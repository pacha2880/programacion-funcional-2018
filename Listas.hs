f1 xss = head (head xss)

f2 xs y = (head xs) y

f3 xs = xs!!1

f4 xs = xs!!2

f5 xss = (xss!!2)!!4

f6 xsss = ((xsss!!2)!!4)!!3

f7 xs f = and (zipWith (f) xs (tail xs))

f8 xs ys = and ((zipWith (==) xs ys) ++ [(length xs) == (length ys)])

f9 xs ys = concat(map(\(x,y) ->(if( x==mi && x==(head ys)) then [x] else [] )++(filter(\n->(n>=x)&&(if(y==ma) then (n<=y) else (n<y)) ) xs)
++(if( y==ma && y==(last ys)) then [y] else [] ))
(zip((mi)++(tail ys)) ((init ys)++(ma))))
where ma = max (last xs) (last ys)
      mi = min (head xs) (head ys) 

f10 xss = and (map(\x -> length xss == length x)xss)

f11 n xs = xs!!n

col xss x = map (!!x) xss 
f13 xss = map (col xss) [0..ultima]
    where 
        ultima = (length xss)-1

f18 xs = filter (b) xs
   where b x = (mod x 2) == 0

f19 xss = map(length) xss

f20 xss = filter (\x -> (mod (length x) 2) == 0) xss

f21 xss = map (filter (\x -> (mod x 2)==1)) xss

f22 xss = map (last.init) xss

f23 x = filter(\n -> (mod x n) == 0) [1..x]

f24 f xs ys = map(\(x,y) -> f x y) (zip xs ys)