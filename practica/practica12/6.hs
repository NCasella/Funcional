data Dir = Izquierda | Derecha | Straight
data Mapa a = Cofre [a] | Nada (Mapa a) | Bifurcacion [a] (Mapa a) (Mapa a)

-- a) =============================================================================

foldM::([a]->b)->(b->b)->([a]->b->b->b)->Mapa a -> b
foldM c n bi (Cofre as)= c as
foldM c n bi (Nada m) = n (foldM c n bi m)
foldM c n bi (Bifurcacion as m1 m2)=bi as (foldM c n bi m1)(foldM c n bi m2)

recM::([a]->b)->(b->Mapa a ->b)->([a]->b->Mapa a->b->Mapa a->b)->Mapa a ->b
recM c n bi (Cofre as )= c as
recM c n bi (Nada m)= n (recM c n bi m) m
recM c n bi (Bifurcacion as m1 m2)= bi as (recM c n bi m1) m1 (recM c n bi m2) m2

-- b) =================================================================================

objects :: Mapa a -> [a]
objects = foldM id id (\as1 as2 as3-> as1++as2++as3)

---------------------------------------------------------------------------------------
mapM :: (a -> b) -> Mapa a -> Mapa b
mapM f = foldM(\as-> Cofre (map f as))id(\as1 m1 m2 ->Bifurcacion (map f as1) m1 m2)

-----------------------------------------------------------------------------------------
has :: (a -> Bool) -> Mapa a -> Bool
has predicado = foldM (\as ->any predicado as)id(\as b1 b2 -> any predicado as || b1 || b2)

----------------------------------------------------------------------------------------

--hasObjectAt :: (a->Bool) -> Mapa a -> [Dir] -> Bool
--hasObjectAt pred m1 (dir:dirs) =recM (\as -> any pred as)(\as m -> as)(\as accl ml accr mr -> chooseDir dir )  -- ??????????????


--------------------------------------------------------------------------------------------


longestPath :: Mapa a -> [Dir]
longestPath =foldM (\_->[Straight])(\ds -> (Straight:ds))(\as ds1 ds2 -> if length ds1> length ds2 then (Izquierda:ds1) else (Derecha:ds2))

------------------------------------------------------------------------------------------------
objectsOfLongestPath :: Mapa a -> [a]
objectsOfLongestPath = recM id (\as m -> as )(\as accl ml accr mr -> if length (longestPath ml) > length (longestPath mr) then as++accl else as++accr)

-------------------------------------------------------------------------------------------------

allPaths :: Mapa a -> [[Dir]]
allPaths =recM(\_->[[]])(\paths m -> map (Straight:)paths )(\_ pathsl ml pathsr mr -> map (Izquierda:) pathsl ++map (Derecha:) pathsr)

-------------------------------------------------------------------------------------------------

