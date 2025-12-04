import Data.Char

verifL :: [Int] -> Bool
verifL xs= even(length xs)

takefinal :: [Int] -> Int -> [Int]
takefinal l n
    |n>= length l =l          ---daca lungimea e mai mare sau egala cu n atunci intoarce lista
    |otherwise = drop(length l - n) l           ---altfel stergem primele length-n caractere


takefinals :: [a] -> Int -> [a]          ---varianta generalizata si pentru siruri de caractere
takefinals l n
    |n>= length l =l          ---daca lungimea e mai mare sau egala cu n atunci intoarce lista
    |otherwise = drop(length l - n) l           ---altfel stergem primele length-n caractere

remove:: [a]-> Int -> [a]
remove l n
    | n>= length l=l
    | otherwise =  (take (n-1) ) l ++ drop(n) l

-- semiPareRec [0,2,1,7,8,56,17,18] == [0,1,4,28,9]
semiPareRec :: [Int] -> [Int]
semiPareRec [] = []
semiPareRec (h:t)
 | even h    = h `div` 2 : t'
 | otherwise = t'
 where t' = semiPareRec t

--- ex 2
myreplicate :: Int-> Int -> [Int]
myreplicate n v= [v| _<-[1..n]]

sumImp :: [Int] -> Int ->Int
sumImp [] s= s
sumImp (h:t) s
    |even h =  sumImp t s
    |otherwise = h+ sumImp t s

 
totalLen :: [String] ->Int-> Int
totalLen [] s= s
totalLen (h:t) s
    |head(h)=='A' = 1+ totalLen t s
    |otherwise = totalLen t s


--- ex 3

nrVocale :: [String] ->Int-> Int
nrVocale [] s= s
nrVocale (h:t) s
    | reverse(h)==h =  
        let count= length[char | char <- h, char `elem` "aeiouAEIOU"]
        in nrVocale t (s+count)
    | otherwise = nrVocale t s
-- nrVocale ["sos", "civic", "palton", "desen", "aerisirea"] == 9

---ex 4

addEven :: [Int]-> Int -> [Int]
addEven [] n= []
addEven (h:t) n
    | even(h) = h : n : addEven t n 
    |otherwise = h :  addEven t n 

-- f 3 [1,2,3,4,5,6] = [1,2,3,3,4,3,5,6,3]

semiPareComp :: [Int] -> [Int]
semiPareComp l = [ x `div` 2 | x <- l, even x ]

---ex 5

divizori :: Int ->[Int]
divizori 0=[]
divizori n=[x|x <-[1..n],  n `mod` x==0]
-- divizori 4 == [1,2,4]


----ex 6

listadiv :: [Int] -> [[Int]]
listadiv []=[[]]
listadiv (h:t)= (divizori h):(listadiv t)

-- listadiv [1,4,6,8] == [[1],[1,2,4],[1,2,3,6],[1,2,4,8]]


---ex 7a

inIntervalRec :: Int -> Int -> [Int] -> [Int]
inIntervalRec n m []=[]
inIntervalRec n m (h:t)
    | h>=n && h<=m = h: inIntervalRec n m t
    |otherwise= inIntervalRec n m t

--ex 7b

inIntervalComp:: Int -> Int -> [Int] -> [Int]
inIntervalComp n m []=[]
inIntervalComp n m xs=[x| x<-xs, x>=n, x<=m]


-- inInterval 5 10 [1..15] == [5,6,7,8,9,10]
-- inInterval 5 10 [1,3,5,2,8,-1] == [5,8]


--ex 8a

pozitiveRec:: [Int]->Int
pozitiveRec []=0
pozitiveRec (h:t)
    |h>0 = 1+ pozitiveRec t
    |otherwise= pozitiveRec t


--ex 8b

pozitiveComp:: [Int]->Int
pozitiveComp xs=length[x|x<-xs, x>0]

-- pozitive [0,1,-3,-2,8,-1,6] == 3

--ex 9a


pozitiiImpareRec:: [Int]-> Int -> [Int]
pozitiiImpareRec [] _=[]
pozitiiImpareRec (h:t) p
    | mod h 2 ==1 = p: pozitiiImpareRec t (p+1)
    | otherwise=  pozitiiImpareRec t (p+1)

---ex 9b

pozitiiImpareComp :: [Int] -> [Int]
pozitiiImpareComp xs = [i | (x, i) <- zip xs [0..], odd x]

-- pozitiiImpare [0,1,-3,-2,8,-1,6,1] == [1,2,5,7]

---ex 10b

multDigitsComp :: String -> Int
multDigitsComp str =
  let digits = [digitToInt c | c <- str, isDigit c]
  in if null digits
     then 1
     else product digits

---ex 10a

multDigitsRec :: String -> Int
multDigitsRec [] = 1
multDigitsRec (x:xs)
  | isDigit x = digitToInt x * multDigitsRec xs
  | otherwise = multDigitsRec xs

-- multDigits "The time is 4:25" == 40
-- multDigits "No digits here!" == 1
