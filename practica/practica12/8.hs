type Name = String
type Content = String
type Path = [Name]
data FileSystem = File Name Content | Folder Name [FileSystem]

foldFS:: (Name->Content->b)