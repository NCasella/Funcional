data Tree a = EmptyT | NodeT a (Tree a) (Tree a)

foldT :: b -> (a->b->b->b)-> Tree a ->b
foldT empty node EmptyT = empty
foldT empty node (NodeT a t1 t2)= node a (foldT empty node t1) (foldT empty node t2)

-------------------------------------------------------------------------

mapT :: (a -> b) -> Tree a -> Tree b
mapT f  = foldT EmptyT (\a t1 t2 -> NodeT a (f t1) (f t2)) 

sumT :: Tree Int -> Int
sumT = foldT 0 (\a n1 n2 -> n1+a+n2)

sizeT :: Tree a -> Int
sizeT = foldT 0 (\a n1 n2 -> n1+n2+1)

heightT :: Tree a -> Int
heightT = foldT 0 (\a n1 n2 0-> 1+ max n1 n2)

preOrder :: Tree a -> [a]
preOrder = foldT [] (\a x1 x2 -> [a]++x1++ x2)

inOrder :: Tree a -> [a]
inOrder = foldT [] (\a x1 x2 -> x1++[a]++ x2)

postOrder :: Tree a -> [a]
postOrder = foldT [] (\a x1 x2 -> x1++ x2++[a])

mirrorT :: Tree a -> Tree a
mirrorT=foldT EmptyT (\a t1 t2 -> NodeT a t2 t1)

countByT :: (a -> Bool) -> Tree a -> Int
countByT f=foldT 0 (\a n1 n2-> if f a then n1+n2+1 else n1+n2 )


