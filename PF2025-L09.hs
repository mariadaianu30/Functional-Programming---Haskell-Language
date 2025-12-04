data Tree = Empty  -- arbore vid
   | Node Int Tree Tree Tree -- arbore cu valoare de tip Int in radacina si 3 fii
      
extree :: Tree
extree = Node 4 (Node 5 Empty Empty Empty) (Node 3 Empty Empty (Node 1 Empty Empty Empty)) Empty

class ArbInfo t where
  level :: t -> Int -- intoarce inaltimea arborelui; pt un arbore vid
                      -- se considera ca are inaltimea 0
  sumval :: t -> Int -- intoarce suma valorilor din arbore
  nrFrunze :: t -> Int -- intoarce nr de frunze al arborelui
-- level extree
-- 3
-- sumval extree
-- 13
-- nrFrunze extree
-- 2

instance ArbInfo Tree where
  ---inaltime arbore
  level Empty =0
  level (Node _ t1 t2 t3)= 1+ max (level t1) (max (level t2) (level t3))

  ------------------

  ----suma valorilor din arbore
  sumval Empty=0
  sumval (Node v t1 t2 t3)=v+ sumval t1 + sumval t2 + sumval t3

  -----nr de frunze al arborelui
  nrFrunze Empty=0
  nrFrunze (Node _ Empty Empty Empty)= 1  ---frunza
  nrFrunze (Node _ t1 t2 t3)= nrFrunze t1 +nrFrunze t2 + nrFrunze t3



class Scalar a where
  zero :: a
  one :: a
  adds :: a -> a -> a
  mult :: a -> a -> a
  negates :: a -> a
  recips :: a -> a

class (Scalar a) => Vector v a where    ---existenta clasei vector e conditionata de existenta clasei scalar

  zerov :: v a
  onev :: v a
  addv :: v a -> v a -> v a -- adunare vector
  smult :: a -> v a -> v a  -- inmultire cu scalare
  negatev :: v a -> v a -- negare vector

instance Scalar Double where
  zero=0
  one=1
  adds a b = a+b
  mult a b =a*b
  negates a= a*(-1)
  recips a =1/a


----Vector bidimensional


data Vec2 a= Vec2 a a
  deriving Show


instance (Scalar a)=> Vector Vec2 a where 
  zerov= Vec2 zero zero
  onev= Vec2 one one
  addv (Vec2 a1 b1) (Vec2 a2 b2)= Vec2 (adds a1 a2) (adds b1 b2)
  smult s (Vec2 a b) = Vec2 (mult s a) (mult s b)
  negatev (Vec2 a b)= Vec2 (negates a) (negates b)

----Vector tridimensional

data Vec3 a= Vec3 a a a
  deriving Show


instance (Scalar a)=> Vector Vec3 a where 
  zerov= Vec3 zero zero zero
  onev= Vec3 one one one
  addv (Vec3 a1 b1 c1) (Vec3 a2 b2 c2)= Vec3 (adds a1 a2) (adds b1 b2) (adds c1 c2)
  smult s (Vec3 a b c) = Vec3 (mult s a) (mult s b) (mult s c)
  negatev (Vec3 a b c)= Vec3 (negates a) (negates b) (negates c)

--addv (Vec2 1 2) (Vec2 3 4) 