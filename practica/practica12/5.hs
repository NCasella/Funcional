
type Record f v =[(f,v)]
data Query f v = Table [Record f v] | Product (Query f v) (Query f v) | Projection (f -> Bool) (Query f v) 
                                                                 | Selection (Record f v -> Bool) (Query f v)



foldQ:: ([Record f v]->b)->(b->b->b)->((f->Bool)->b->b)->((b->Bool)->b->b)->Query f v ->b
foldQ t pt pn s Table records= 