data BST3 a = Cero| Dos  Int Int (BST3 a) a (BST3 a) | Tres Int Int (BST3 a) a (BST3 a) a (BST3 a)  


fold2_3::b->(Int->Int->b->a->b->b)->(Int->Int->b->a->b->a->b->b)->BST3 a ->b
fold2_3 h n t Cero=h
fold2_3 h n t (Dos n1 n2 x1 a x2) = n n1 n2 (fold2_3 h n t x1) a (fold2_3 h n t x2)
fold2_3 h n t (Tres n1 n2 x1 a1 x2 a2 x3) = t n1 n2 (fold2_3 h n t x1) a1 (fold2_3 h n t x2) a2 (fold2_3 h n t x3)

recr2_3:: b-> (Int -> Int -> BST3 a -> b -> a -> BST3 a -> b -> b)-> (Int -> Int -> BST3 a -> b -> a -> BST3 a -> b -> a -> BST3 a -> b -> b)-> BST3 a -> b
recr2_3 h n t Cero = h
recr2_3 h n t (Dos n1 n2 l a r) =n n1 n2 l (recr2_3 h n t l) a r (recr2_3 h n t r)
recr2_3 h n t (Tres n1 n2 l a1 m a2 r) = t n1 n2 l (recr2_3 h n t l) a1 m (recr2_3 h n t m) a2 r (recr2_3 h n t r)


t = Tres 3 5 (Dos 1 1 Cero 1 Cero)  2 (Dos 1 1 Cero 3 Cero) 4 (Dos 1 1 Cero 5 Cero)  

inOrder = fold2_3[](\_ _ l x r -> l ++ [x] ++ r)(\_ _ l x1 m x2 r -> l ++ [x1] ++ m ++ [x2] ++ r)  
cantElementos =fold2_3 0(\_ _ l _ r -> 1 + l + r)(\_ _ l _ m _ r -> 2 + l + m + r)
height=fold2_3 0(\_ _ x1 a x2 -> 1+ max x1 x2)(\_ _ x1 a1 x2 a2 x3 -> 1+max(max x1 x2)x3)
search x = recr2_3 False (\_ _ l _ a r _ ->
      case compare x a of
        EQ -> True
        LT -> search x l
        GT -> search x r)
        (\_ _ l _ a1 m _ a2 r _ -> case () of
        _ | x == a1 -> True
          | x == a2 -> True
          | x < a1  -> search x l
          | x < a2  -> search x m
          | otherwise -> search x r)
