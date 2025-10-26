data Tree a = EmptyT | NodeT a (Tree a) (Tree a)

foldT :: b -> (a->b->b->b)-> Tree a ->b
foldT empty node EmptyT = empty
foldT empty node (NodeT a t1 t2)= node a (foldT empty node t1) (foldT empty node t2)

-------------------------------------------------------------------------------------

mapT :: (a -> b) -> Tree a -> Tree b
mapT f=foldT EmptyT (\a t1 t2 -> NodeT (f a) t1 t2) 
--------------------------------------------------------------------------------------
sumT :: Tree Int -> Int
sumT=foldT 0 (\a n1 n2 -> n1+a+n2)
---------------------------------------------------------------------------------------
sizeT :: Tree a -> Int
sizeT =foldT 0 (\a n1 n2 -> n1+n2+1)
-----------------------------------------------------------------------------------------
heightT :: Tree a -> Int
heightT=foldT 0 (\a n1 n2 -> 1+ max n1 n2)
------------------------------------------------------------------------------------------
preOrder :: Tree a -> [a]
preOrder=foldT [] (\a x1 x2 -> [a]++x1++ x2)
-------------------------------------------------------------------------------------------
inOrder :: Tree a -> [a]
inOrder=foldT [] (\a x1 x2 -> x1++[a]++ x2)
-------------------------------------------------------------------------------------------
postOrder :: Tree a -> [a]
postOrder=foldT [] (\a x1 x2 -> x1++ x2++[a])
--------------------------------------------------------------------------------------------
mirrorT :: Tree a -> Tree a
mirrorT=foldT EmptyT (\a t1 t2 -> NodeT a t2 t1)
--------------------------------------------------------------------------------------------
countByT :: (a -> Bool) -> Tree a -> Int
countByT f=foldT 0 (\a n1 n2-> if f a then n1+n2+1 else n1+n2 )
-------------------------------------------------------------------------------------------
partitionT :: (a -> Bool) -> Tree a -> ([a], [a])
partitionT f= foldT ([],[])(\a (l1,r1) (l2,r2)->
    let res=(l1++l2,r1++r2) in 
        if f a then (a:(fst res), snd res)
        else (fst res, a:(snd res) )
        )
---------------------------------------------------------------------------------------------

zipWithT :: (a->b->c) -> Tree a -> Tree b -> Tree c
zipWithT f t1 =foldT(\_ -> EmptyT)(\x fl fr t2 -> case t2 of
                    EmptyT        -> EmptyT
                    NodeT y l2 r2 -> NodeT (f x y) (fl l2) (fr r2))t1

-----------------------------------------------------------------------------


-- c)========================================================================================
recT::b->(a->Tree a->b->Tree a->b->b)->Tree a ->b
recT empty node EmptyT =empty 
recT empty node (NodeT a t1 t2) =node a t1 (recT empty node t1) t2 (recT empty node t2)

-- d)=========================================================================================
insertT :: a -> Tree a -> Tree a
insertT x=recT(NodeT a EmptyT EmptyT) (\a t1 r1 t2 r2-> if x<a then NodeT x r1 t2 else NodeT x t1 r2)

caminoHasta :: Eq a => a -> Tree a -> [a]
caminoHasta a=recT [] (\a tl rl tr rr -> )

t =
  NodeT 5
    (NodeT 2 EmptyT (NodeT 3 EmptyT EmptyT))
    (NodeT 8 (NodeT 7 EmptyT EmptyT) EmptyT)