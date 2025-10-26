
type Record f v =[(f,v)]

data Query f v = Table [Record f v] | Product (Query f v) (Query f v) | Projection (f -> Bool) (Query f v) 
                                                                 | Selection (Record f v -> Bool) (Query f v)

-- a) =======================================================================================================================

foldQ:: ([Record f v]->b)->(b->b->b)->((f->Bool)->b->b)->((Record f v->Bool)->b->b)->Query f v ->b
foldQ t pt pn s (Table records)= t records
foldQ t pt pn s (Product q1 q2)= pt (foldQ t pt pn s q1 )(foldQ t pt pn s q2)
foldQ t pt pn s (Projection f q)= pn f (foldQ t pt pn s q)
foldQ t pt pn s (Selection f q)=  s f (foldQ t pt pn s q)

-- b) =======================================================================================================================
