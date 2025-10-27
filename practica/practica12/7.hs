data GTree a = GNode a [GTree a]

foldGT::(a->c->b)->([b]->c)->GTree a ->b 
foldGT g k (GNode a ts)= g a (k (map (foldGT g k ) ts))

