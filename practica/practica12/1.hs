data ExpA = Cte Int | Suma ExpA ExpA | Prod ExpA ExpA

foldExpA::(Int ->b)->(b->b->b)->(b->b->b)->ExpA->b
foldExpA c s p (Cte n) = c n
foldExpA c s p (Suma e1 e2)=s (foldExpA c s p e1) ( foldExpA c s p e2)
foldExpA c s p (Prod e1 e2)=p (foldExpA c s p e1) ( foldExpA c s p e2)
-- b) ==================================================================================



---------------------------------------------------------------------
cantidadDeCeros::ExpA -> Int
cantidadDeCeros = foldExpA (\n-> if n==0 then 1 else 0)(\n1 n2 -> n1+n2)(\n1 n2 -> n1+n2)

----------------------------------------------------------------------
noTieneNegativosExplicitos::ExpA -> Bool 
noTieneNegativosExplicitos = foldExpA(>0)(\n1 n2 -> n1 && n2)(\n1 n2 -> n1 && n2)


----------------------------------------------------------------------
evalExpA' ::ExpA->Int
evalExpA' = foldExpA id (+)(*)

-- d) ===================================================================================

recExpA::(Int -> b)->(b->ExpA ->b->ExpA->b)->(b->ExpA->b->ExpA ->b)->ExpA ->b
recExpA c s p (Cte n)=c n  
recExpA c s p (Suma e1 e2)=s (recExpA c s p e1) e1 (recExpA c s p e2) e2
recExpA c s p (Prod e1 e2)=p (recExpA c s p e1) e1 (recExpA c s p e2) e2

-- e) ====================================================================================

cantDeSumaCeros :: ExpA -> Int
--cantDeSumaCeros=snd . foldExpA (\n-> (n==0,0))(\(b1,n1) (b2,n2) -> (False ,n1+n2 + if b1 || b2 then 1 else 0))(\(b1,n1) (b2,n2) ->(False, n1+n2))
cantDeSumaCeros= recExpA(\n->if n==0 then 1 else 0)(\resl l resr r -> if resl==1 ||resr==1 then 1 else 0)(\_ _ _ _->0)
-----------------------------------------------------------------------------------------

cantDeProdUnos:: ExpA->Int
cantDeProdUnos = snd.foldExpA(\n->(n==1,0) )(\(b1,n1) (b2,n2) -> (False,n1+n2))(\(b1,n1)(b2,n2)-> (False,n1+n2+ if b1||b2 then 1 else 0))

ex = Suma (Suma (Cte 0) (Prod (Cte 0) (Cte 3))) (Suma (Prod (Cte 0) (Cte 1)) (Cte 0))