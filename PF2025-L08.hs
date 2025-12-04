class Collection c where
  empty :: c key value
  singleton :: key -> value -> c key value
  insert
      :: Ord key
      => key -> value -> c key value -> c key value
  clookup :: Ord key => key -> c key value -> Maybe value
  delete :: Ord key => key -> c key value -> c key value
  keys :: c key value -> [key]
  values :: c key value -> [value]
  toList :: c key value -> [(key, value)]
  fromList :: Ord key => [(key,value)] -> c key value

  keys=map fst.toList     ---ia prima componenta din fiecare tuplu
  values=map snd.toList   ---ia a doua componenta
  fromList = foldr (\(k,v) acc -> insert k v acc) empty --parcurge fiecare pereche cheie-valoare si o insereaza in colectie

newtype PairList k v
  = PairList { getPairList :: [(k, v)] }
  deriving Show

instance Collection PairList where
  empty=PairList []

  singleton k v= PairList [(k,v)]
  insert k v (PairList xs)=
    PairList (ins xs)
    where 
      ins []= [(k,v)]
      ins ((k', v'):rest)
        |k==k'  =(k,v):rest   ---daca e acceasi cheie, inlocuieste perechea
        |otherwise =(k', v'):ins rest    ---pastreaza perechea si continua cautarea
  clookup k (PairList xs)=
    case Prelude.lookup k xs of
      Just v-> Just v ---daca exista, returneaza valoare
      Nothing -> Nothing    ---daca nu exista, atunci nu returneaza nimic
  delete k (PairList xs)=
    PairList (filter(\(k', _)->k' /=k)xs)
  ---filter pastreaza doar elementele care corespund conditiilor puse
  ---verifica daca cheia din lista e diferita de cheia de sters
  toList (PairList xs)=xs



data SearchTree key value
  = Empty
  | BNode
      (SearchTree key value) -- elemente cu cheia mai mica
      key                    -- cheia elementului
      (Maybe value)          -- valoarea elementului
      (SearchTree key value) -- elemente cu cheia mai mare

instance Collection SearchTree where
  empty=Empty
  singleton k v= BNode Empty k (Just v) Empty
  ---creeaza un arbore cu un singur nod, adica in stanga si in dreapta nu pune nimic
  insert k v Empty= BNode Empty k (Just v) Empty

  insert k v (BNode st k' mv dr)
    |k>k' = BNode st k' mv (insert k v dr)
    |k<k' = BNode (insert k v st) k' mv dr
    |otherwise = BNode st k' (Just v) dr
  
  clookup k Empty= Nothing 
  clookup k (BNode st k' mv dr)
    |k>k' = clookup k dr
    |k<k' = clookup k st
    |otherwise = mv

  delete k Empty= Empty
  delete k (BNode st k' mv dr)
    |k<k' =  BNode(delete k st) k' mv dr
    |k>k' = BNode st k' mv (delete k dr)
    |otherwise = BNode st k' Nothing dr 
  
  toList Empty = []

  toList (BNode st k mv dr) =
    toList st ++                
    (case mv of
        Just v  -> [(k, v)]     
        Nothing -> []) ++        
    toList dr                    

data Punct = Pt [Int]

data Arb = Vid | F Int | N Arb Arb
          deriving Show

class ToFromArb a where
 	    toArb :: a -> Arb
	    fromArb :: Arb -> a
-- Pt [1,2,3]
-- (1, 2, 3)

-- Pt []
-- ()

instance Show Punct where
  show (Pt xs) = case xs of
    [] -> "()"
    _  -> "(" ++ inner xs ++ ")"
    where
      inner [x]    = show x
      inner (x:xs) = show x ++ ", " ++ inner xs

instance ToFromArb Punct where

  toArb (Pt xs) = build xs
    where
      build []     = Vid
      build (y:ys) = N (F y) (build ys)

  fromArb Vid     = Pt []
  fromArb (F x)   = Pt [x]
  fromArb (N x1 x2) =
    let Pt a = fromArb x1
        Pt b = fromArb x2
    in Pt (a ++ b)



  ---transforma un punct in arbore


-- toArb (Pt [1,2,3])
-- N (F 1) (N (F 2) (N (F 3) Vid))
-- fromArb $ N (F 1) (N (F 2) (N (F 3) Vid)) :: Punct
--  (1,2,3)
data Geo a = Square a | Rectangle a a | Circle a
    deriving Show

class GeoOps g where
  perimeter :: (Floating a) => g a -> a
  area :: (Floating a) =>  g a -> a

instance GeoOps Geo where
  perimeter (Square l)  =4*l
  perimeter (Rectangle l w) =2*l+2*w
  perimeter (Circle r)  =2*pi*r

  area (Square l)= l*l
  area (Rectangle l w)=l*w
  area (Circle r)=pi*r*r

  ---clasa eq stabileste egalitatea dintre valori
instance(Floating a, Eq a)=> Eq (Geo a) where
  g1==g2 = perimeter g1==perimeter g2



-- ghci> pi
-- 3.141592653589793

