data GTree a = GNode a [GTree a]

foldGT::(a->c->b)->([b]->c)->GTree a ->b 
foldGT g k (GNode a ts)= g a (k (map (foldGT g k ) ts))

mapGT :: (a-> b)-> GTree a-> GTree b
mapGT f = foldGT (\a cs -> GNode (f a) cs) id

sizeGT::GTree a->Int
sizeGT =foldGT(\a s ->1)sum