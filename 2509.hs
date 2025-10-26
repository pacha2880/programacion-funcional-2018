miMap f xs = [f x | x <-xs]
miFilter f xs = [x | x<-xs, f x]
miZip xs ys = [(xs!!i,ys!!i)|i<-[0..n]]
  where
    n= (min (length xs) (length ys)) - 1

miZip2 xs ys = [[(x,y)|x<-xs]|y<-ys]