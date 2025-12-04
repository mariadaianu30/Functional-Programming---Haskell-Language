---Ex 1. Apples and Oranges

data Fruct
  = Mar String Bool
  | Portocala String Int

ionatanFaraVierme = Mar "Ionatan" False
goldenCuVierme = Mar "Golden Delicious" True
portocalaSicilia10 = Portocala "Sanguinello" 10
listaFructe = [Mar "Ionatan" False,
                Portocala "Sanguinello" 10,
                Portocala "Valencia" 22,
                Mar "Golden Delicious" True,
                Portocala "Sanguinello" 15,
                Portocala "Moro" 12,
                Portocala "Tarocco" 3,
                Portocala "Moro" 12,
                Portocala "Valencia" 2,
                Mar "Golden Delicious" False,
                Mar "Golden" False,
                Mar "Golden" True]

---Verificam daca o portocala este din Sicilia

ePortocalaDeSicilia :: Fruct -> Bool
ePortocalaDeSicilia (Portocala soi _)
    | soi == "Tarocco" || soi == "Moro" || soi == "Sanguinello" = True
    | otherwise         =False
ePortocalaDeSicilia _ = False   --caz de baza pentru alte ipuri de fructe
---daca nu pun cazul de baza imi da eroare pe mar


---input-uri
test_ePortocalaDeSicilia1 =
    ePortocalaDeSicilia (Portocala "Moro" 12) == True
test_ePortocalaDeSicilia2 =
    ePortocalaDeSicilia (Mar "Ionatan" True) == False


---numaram cate felii de portocale din Sicilia sunt in lista
nrFeliiSicilia :: [Fruct] -> Int
nrFeliiSicilia lista= sum[felii| Portocala soi felii <- lista, ePortocalaDeSicilia(Portocala soi felii)]

---facem suma de felii, variabila pe care o extrag din structura declarata . fac asta pt fiecare fruct din lista si testez cu functia de mai sus daca e portocala de sicilia
test_nrFeliiSicilia = nrFeliiSicilia listaFructe == 52


---numaram cate mere cu viermi sunt in lista
nrMereViermi :: [Fruct] -> Int
nrMereViermi lista= length[viermi| Mar soi viermi <-lista, viermi==True]

---determinam lungimea listei in care adaugam doar merele cu viermi

test_nrMereViermi = nrMereViermi listaFructe == 2



------EX2. PAW PATROL---------------


type NumeA = String
type Rasa = String
data Animal = Pisica NumeA | Caine NumeA Rasa
    deriving Show

-----a. daca animalul este pisica, atunci returnam Meow!, daca e caine, Woof!


vorbeste :: Animal -> String
vorbeste (Pisica _) = "Meow!"
vorbeste (Caine _ _) = "Woof!"


---b. daca animalul este caine, returnam rasa lui, altfel Nothing
rasa :: Animal -> Maybe String
rasa (Pisica _) = Nothing
rasa (Caine _ r) = Just r

-----EX3. Matrix Resurrections

data Linie = L [Int]
   deriving Show
data Matrice = M [Linie]
   deriving Show


---a. verificam daca suma elementelor din fiecare linie este egala cu n

verifica :: Matrice -> Int -> Bool
verifica (M linii) n= foldr( \(L elems) acc -> acc && sum elems==n) True linii
---accesam fiecare linie cu foldr
---pt fiecare linie extragem elementele folosind elems  si verificam daca suma lor e egala cu n


test_verif1 = verifica (M[L[1,2,3], L[4,5], L[2,3,6,8], L[8,5,3]]) 10 == False
test_verif2 = verifica (M[L[2,20,3], L[4,21], L[2,3,6,8,6], L[8,5,3,9]]) 25 == True


---b. verificam daca liniile de lungime n au doar elemente pozitive
doarPozN :: Matrice -> Int -> Bool
doarPozN (M linii) n= foldr(\(L elems) acc->
                            if length elems==n              ---testam doar liniile de lungime n
                                then acc && all (>0) elems      ---daca au lungime n atunci testam daca au doar elemente pozitive
                                else acc) True linii            ---in caz contrar trecem la linia urmatoare

testPoz1 = doarPozN (M [L[1,2,3], L[4,5], L[2,3,6,8], L[8,5,3]]) 3 == True

testPoz2 = doarPozN (M [L[1,2,-3], L[4,5], L[2,3,6,8], L[8,5,3]]) 3 == False


---c. verificam daca matricea este corecta, adica toate liniile au aceeasi lungime
corect :: Matrice -> Bool
corect (M []) = True
corect (M (L h : t)) =
    foldr (\(L elems) acc -> acc && length elems == length h) True t

testcorect1 = corect (M[L[1,2,3], L[4,5], L[2,3,6,8], L[8,5,3]]) == False
testcorect2 = corect (M[L[1,2,3], L[4,5,8], L[3,6,8], L[8,5,3]]) == True




----Turtle!

---a
data Orientation= N|NE|S|SE|W|NW|SW|E       ---cele 8 directii
    deriving Show


data Turtle = Testoasa Int Int Orientation  ---coordonate si orientare
     deriving Show

--b
data Action = Step | Turn       ---actiunile testoasei
    deriving Show

data Command = Do Action
             | Repeat Action  Int
             | Seq Command Command
             | Wait
    deriving Show


step :: Turtle -> Turtle        ---mutarea testoasei in functie de orientare
step (Testoasa x y N)  = Testoasa x (y+1) N
step (Testoasa x y NE) = Testoasa (x+1) (y+1) NE
step (Testoasa x y E)  = Testoasa (x+1) y E
step (Testoasa x y SE) = Testoasa (x+1) (y-1) SE
step (Testoasa x y S)  = Testoasa x (y-1) S
step (Testoasa x y SW) = Testoasa (x-1) (y-1) SW
step (Testoasa x y W)  = Testoasa (x-1) y W
step (Testoasa x y NW) = Testoasa (x-1) (y+1) NW

turn :: Turtle -> Turtle    ---intoarcerea testoasei la dreapta cu 45 de grade
turn (Testoasa x y N)  = Testoasa x y NE
turn (Testoasa x y NE) = Testoasa x y E
turn (Testoasa x y E)  = Testoasa x y SE
turn (Testoasa x y SE) = Testoasa x y S
turn (Testoasa x y S)  = Testoasa x y SW
turn (Testoasa x y SW) = Testoasa x y W
turn (Testoasa x y W)  = Testoasa x y NW
turn (Testoasa x y NW) = Testoasa x y N


exec:: Turtle->Command->Turtle
exec t (Do Step)= step t
exec t (Do Turn)= turn t
exec t Wait= t
exec t (Repeat action 0) = t
exec t (Repeat action n)= exec (exec t (Repeat action (n-1))) (Do action)
exec t (Seq c1 c2)= exec (exec t c1) c2

getPizza :: Turtle -> [Command] -> Turtle
getPizza t []= t
getPizza t (x:xs)= getPizza (exec t x) xs       ---pt fiecare comanda din lista de comenzi aplicam dunctia de executare in care tratam fiecare comanda

getPizza2:: Turtle->[Command] ->Turtle

getPizza2 t l= foldl exec t l


t0:: Turtle
t0 = Testoasa 0 0 N

cmd:: [Command]
cmd=[Do Turn, Do Step, Wait, Repeat Step 4]