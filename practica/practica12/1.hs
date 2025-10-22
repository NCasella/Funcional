data ExpA = Cte Int | Suma ExpA ExpA | Prod ExpA ExpA

foldExpA::(Int ->b)->(b->b->b)->(b->b->b)->ExpA->b
foldExpA c s p (Cte n) = c n
foldExpA c s p (Suma e1 e2)=s (foldExpA c s p e1) ( foldExpA c s p e2)
foldExpA c s p (Prod e1 e2)=p (foldExpA c s p e1) ( foldExpA c s p e2)

recExpA::(Int -> b)->(ExpA -> b->ExpA -> b->b)->(ExpA -> b->ExpA -> b->b)->ExpA->b
recExpA c s p (Cte n)=c n  
recExpA c s p (Suma e1 e2)=s e1 (recExpA c s p e1) e2 (recExpA c s p e2)
recExpA c s p (Prod e1 e2)=p e1 (recExpA c s p e1) e2 (recExpA c s p e2)

--B
---------------------------------------------------------------------
cantidadDeCeros::ExpA -> Int
cantidadDeCeros = foldExpA (\n-> if n==0 then 1 else 0)(\n1 n2 -> n1+n2)(\n1 n2 -> n1+n2)

noTieneNegativosExplicitos::ExpA -> Bool 
noTieneNegativosExplicitos = foldExpA()