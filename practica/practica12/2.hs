data ExpA = Cte Int | Suma ExpA ExpA | Prod ExpA ExpA --( ͡° ͜ʖ ͡°)

data EA = Const Int | BOp BinOp EA EA
data BinOp = Sum | Mul

-- a)
foldEA:: (Int->b)->(BinOp -> b -> b ->b) ->EA -> b
foldEA c bop (Const n)=c n 
foldEA c bop (BOp op e1 e2)=bop op (foldEA c bop e1)(foldEA c bop e2)

-- b) =========================================================================
noTieneNegativosExplicitosEA :: EA -> Bool
noTieneNegativosExplicitosEA = foldEA(>0)(\_ b1 b2 -> b1&&b2)
-------------------------------------------------------------------
simplificarEA' :: EA -> EA
simplificarEA'= foldEA Const (\b e1 e2 -> simpB b e1 e2)

simpB::BinOp->EA->EA->EA
simpB Sum (Const 0) e2 = e2
simpB Sum e1 (Const 0) = e1
simpB Mul e1 (Const 0) = Const 0
simpB Mul (Const 0) e2 = Const 0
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
showOp Sum e1 e2 = (['(']++e1 ++ ['+']++e2++[')'])
showOp Mul e1 e2 = (['(']++e1 ++ ['*']++e2++[')'])

------------------------------------------------------------------

ea2ExpA' :: EA -> ExpA
ea2ExpA' = foldEA Cte bop2ExpA

bop2ExpA::BinOp ->ExpA ->ExpA ->ExpA
bop2ExpA Sum e1 e2 = Suma e1 e2
bop2ExpA Mul e1 e2 = Prod e1 e2 

------------------------------------------------------------------




ea= BOp Mul (BOp Sum (Const 4)(Const 3))(Const 2)


