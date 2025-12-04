{-
[x^2 |x <- [1..10], x `rem` 3 == 2]
[(x,y) | x <- [1..5], y <- [x..(x+2)]]
[(x,y) | x <- [1..3], let k = x^2, y <- [1..k]]
[x | x <- "Facultatea de Matematica si Informatica", elem x ['A'..'Z']]
[[x..y] | x <- [1..5], y <- [1..5], x < y]
-}

---ex 2
---lista divizorilor primi
factori :: Int -> [Int]
factori n = [d | d <- [1..n], n `mod` d == 0]

----ex 3 
--determinare numar prim 

prim :: Int -> Bool
prim n = length (factori n) == 2 ---ne folosim de functia definita anterior


----ex 4
--determinare nr prime din interval
numerePrime :: Int -> [Int]
numerePrime n = [x | x <- [2..n], prim x] ---selectam nr doar nr care indeplinesc conditia de prim


--ex 5
---face perechi din numerele identice din fiecare array introdus
myzip3 :: [Int] -> [Int] -> [Int] -> [(Int, Int, Int)]
myzip3 xs ys zs = [(x, y, z) | ((x, y), z) <- zip (zip xs ys) zs] 


--ex 6 
---lista primelor elemente din fiecare pereche
firstEl :: [(a, b)] -> [a]      --luam fiecare element din fiecare pereche
firstEl ts = map (fst) ts

---ex 7
---lista formata din suma elementelor din fiecare lista
sumList :: [[Int]] -> [Int]
sumList ls = map sum ls     

---ex 8
---nr pare sunt injumatatite si cele impare sunt dublate
prel2_aux x
    | mod x 2 == 0  = div x 2           ---predefinim o functie care sa aplice conditiile pe fiecare nr
    | otherwise     = 2 * x
prel2 :: [Int] -> [Int]
prel2 [] = []
prel2 xs = map prel2_aux xs         ---folosim functia creata pentru map


--ex 9
continCar :: Char -> [String] -> [String]
continCar c ss = filter (elem c) ss     ---creeaza o lista cu sirurile care contin elementul c


---ex 10
---patratele nr impare din lista
patrateImpare :: [Int] -> [Int]
patrateImpare xs = map (^ 2) (filter odd xs)            ---folosesc pe functia map ridicarea la patrat ca sa introduc in lista patratele nr imapare
---pe filter aplic odd ca sa le selectez doar pe cele impare


---ex 11
patratePozImpare :: [Int] -> [Int]
patratePozImpare xs = map (^ 2) (map snd (filter (\(x, y) -> odd x) (zip [1..] xs)))
----zip creaza o lista formata din perechi de forma pozitia elementului si elementul
---peste lista creata se aplica filter ca sa selectam nr aflate doar pe pozitii impare
---cu map cream lista finala in care ridicam la patrat nr selectate



--ex 12
numaiVocale :: [String] -> [String]
numaiVocale = map (filter isVowel)          --facem map dupa ce filtram vectorul de siruri de caractere si extragem doar vocalele din fiecare cuvant
                where isVowel c = elem c "aeiouAEIOU"       ---declaram o functie locala in care se testeaza daca o litera e vocala in alfabetul englez

---ex 13
mymap :: (a -> b) -> [a] -> [b] ----functie map definita manual
---conversia fiecarui element din lista in alt tip de element
mymap f [] = []         ---caz de baza
mymap f (x : xs) = f x : mymap f xs ---aplicam functia f pe primul element si apoi apelam recursiv functia pe restul listei



myfilter :: (a-> Bool)-> [a]-> [a]          --functie filter definita manual
myfilter p [] = []
myfilter p (x : xs)                
    | p x == True   = x : myfilter p xs     ---daca elementul respecta conditia il adaugam in lista rezultata
    | otherwise     = myfilter p xs     ---altfel trecem mai departe fara sa il adaugam