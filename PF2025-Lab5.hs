
---ex 3
allVerifies :: (Int -> Bool) -> [Int] -> Bool
allVerifies p = foldr (\x acc -> p x && acc) True
---verifica prima data predicatul pe ultimul element din lista 
---daca da True, adica daca elementul dat indeplineste conditia continua cu restul de elemente din lista
---daca verificarea da False, atunci se opreste


---ex 4
anyVerifies :: (Int -> Bool) -> [Int] -> Bool
anyVerifies p = foldr (\x acc -> p x || acc) False

---ex 5

mapFoldr :: (a -> b) -> [a] -> [b]
mapFoldr f = foldr (\x acc -> f x : acc) []



filterFoldr :: (a -> Bool) -> [a] -> [a]
filterFoldr p = foldr (\x acc -> if p x then x : acc else acc) []


--ex 6

listToInt :: [Integer]-> Integer
listToInt f =  foldl(\acc x -> acc * 10 + x) 0 f

--accesul la foldl se face invers decat la foldr
--adica se ia primul element din lista si se aplica functia pe el si pe acum


---ex 7

--a 

rmChar :: Char -> String -> String
rmChar f= foldr (\x acc -> if x == f then acc else x : acc) []
---aici luam caracter cu caracter din string si veridicam daca e identic cu caracterul dat


---b
rmCharsRec :: String -> String -> String
rmCharsRec "" s=s
rmCharsRec  (c: cs) s= rmCharsRec cs( rmChar c s)         ---aplicam recursiv pe fiecare element din lista

--c 

rmCharsFold :: [Char] -> String -> String
rmCharsFold f = foldr (\x acc -> if elem x f then acc else x : acc) []
---folosim functia elem care verifica daca un element se afla intr-o lista


---ex 8
myReverse :: [a] -> [a]
myReverse = foldl (\acc x -> x : acc) []
---luam fiecare element din lista si il adaugam la inceputul acumulatorului


--ex 9

myElem:: Int->[Int]->Bool
myElem f= foldr(\x acc -> if x /=f then acc else True) False
---verificam daca elementul dat se afla in lista

--ex 10
myUnzip :: [(a, b)] -> ([a], [b])
myUnzip = foldr (\(x, y) (xs, ys) -> (x:xs, y:ys)) ([], []) 


---ex 11

union:: [Int]-> [Int]-> [Int]
union f g= foldr(\x acc -> if not(elem x g) then x:acc else acc) g f

---ex 12

intersect:: [Int]->[Int]->[Int]

intersect f g= foldr(\x acc -> if elem x g then x:acc else acc) [] f
