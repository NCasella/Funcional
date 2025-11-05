type Name = String
type Content = String
type Path = [Name]
data FileSystem = File Name Content | Folder Name [FileSystem]

foldFS:: (Name->Content->b)->(Name->[b]->b)->FileSystem->b
foldFS file folder (File n c)=file n c 
foldFS file folder (Folder n fs)=folder n (map (foldFS file folder) fs)

recFS::(Name->Content->b)->(Name->[FileSystem]->[b]->b)->FileSystem->b
recFS file folder (File n c)= file n c 
recFS file folder (Folder n fs)= folder n fs (map (recFS file folder) fs )

-- b) ======================================================================
amountOfFiles :: FileSystem-> Int
amountOfFiles =foldFS(\_ _ -> 1)(\_ cs-> length cs )

----------------------------------------------------------------------------

find :: Name-> FileSystem-> Maybe Content
find name fs =foldFS(\n content-> if n==name then Just content else Nothing)(\n cs -> elem)

findMaybe::[FileSystem]->Maybe Content
