--devolver mayor
f1 a b = if(a>b) then a else b
--mayor de tres
f2 a b c = if(a>b) then ( if(a>c) then a else c) else (if(b>c) then b else c)
--mayor de cuatro
f3 a b c d = if(a>b) then (if(a>c) then (if(a>d) then a else d) else (if(c>d) then c else d)) 
                     else (if(b>c) then (if(b>d) then b else d) else (if(c>d) then c else d))
--parciales final instancia aprobar reprobar
f10 p1 p2 f s = if(p1 + p2 + f== 0) then "abandono" else (if(p1+p2>101) then "aprobado" 
                else (if(f>50) then "aprobado" 
                else(if(s==51) then  (if(p1+p2>= 52) then"aprobado" else "repobado") 
                else "reprobado")))
--fecha mayor
f11 (a,b,c) (a1,b1,c1) = if(c>c1) then (a,b,c) else (if(c==c1) then (if(b>b1) then (a,b,c)
                         else (if(b==b1) then (if(a>a1) then (a,b,c) else (a1,b1,c1))
                         else (a1,b1,c1))) else (a1,b1,c1))

