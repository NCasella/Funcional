data EA = Const Int | BOp BinOp EA EA
data BinOp = Sum | Mul


foldEA:: (Int->b)->(BinOp -> b -> b ->b) ->EA -> b
foldEA c b (Const n)=c n 
foldEA c b (BOp bin e1 e2)= BOp bin (foldEA c bin e1) (foldEA c bin e2)
-- =========================================================================
noTieneNegativosExplicitosEA :: EA -> Bool
noTieneNegativosExplicitosEA = foldEA(<0)(\b1 b2 -> b1&&b2)(\b1 b2 -> b1&&b2)
-------------------------------------------------------------------
simplificarEA' :: EA -> EA
simplificarEA'= foldEA id (\b e1 e2 -> simpB b e1 e2)

simpB Sum (Const 0) e2 = e2
simpB Sum e1 (Const 0) = e1
simpB Mul e1 (Const 0) = Const 0
simpB Mul (Const 0) e2 =Const 0
simpB Mul e1 (Const 1) = e1
simpB Mul (Const 1) e2 = e2
simpB op e1 e2 = BOp op e1 e2

------------------------------------------------------------------

evalEA' :: EA -> Int
evalEA'= foldEA id evalOp'

evalOp'::BinOp ->Int -> Int ->Int
evalOp' Sum n1 n2 = n1+n2
evalOp' Mul n1 n2 =n1*n2 

------------------------------------------------------------------

showEA :: EA -> String
showEA = foldEA show showOp

showOp::BinOp -> String ->String ->String
showOp Sum e1 e2 = (e1 ++ ['+']++e2)
showOp Mul e1 e2 = (e1 ++ ['*']++e2)

------------------------------------------------------------------

ea2ExpA' :: EA -> ExpA
ea2ExpA' = foldEA Cte bop2ExpA

bop2ExpA::BinOp ->ExpA ->ExpA ->ExpA
bop2ExpA Sum e1 e2 = Suma e1 e2
bop2ExpA Mul e1 e2 = Mult e1 e2 






