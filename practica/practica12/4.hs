type Record f v = [(f,v)]
type Table f v = [ Record f v ]

-- a) ==========================================================================
select :: (Record f v -> Bool) -> Table f v -> Table f v
select f  = foldr (\record res -> if f record then record:res else res)[]

--------------------------------------------------------------------------------
project :: (Record f v-> Bool) -> Table f v -> Table f v
project  f =foldr(\record res-> if f record then record:res else res)[]

---------------------------------------------------------------------------------
conjunct :: (a -> Bool) -> (a -> Bool) -> a -> Bool
conjunct f1 f2 a=  f1 a && f2 a

----------------------------------------------------------------------------------
crossWith:: (a -> b -> c) -> [a] -> [b] -> [c]
crossWith f xs ys = foldr(\a res -> foldr(\b res-> f a b:res)[]ys)[]xs
-----------------------------------------------

productT :: Table f v -> Table f v -> Table f v
productT =crossWith(\r1 r2-> r1++r2)
------------------------------------------------------------------------------------


personas =[[("nombre","Graciela"),("apellido","H"),("edad", "42"),("género","F"),("salario","120")], [("nombre","Alonso"),("apellido","Ch"),("edad", "35"),("género","M"),("salario","250")], [("nombre","Adela"),("apellido","G"),("edad", "39"),("género","F"),("salario","130")], [("nombre","Fer"),("apellido","R"),("edad", "22"),("género","X"),("salario","100")], [("nombre","Felipe"),("apellido","W"),("edad", "50"),("género","M"),("salario","280")]]

