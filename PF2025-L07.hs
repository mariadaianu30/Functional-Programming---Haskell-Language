data Expr = Const Int -- integer constant
          | Expr :+: Expr -- addition
          | Expr :*: Expr -- multiplication
           deriving Eq

data Operation = Add | Mult deriving (Eq, Show)

data Tree = Lf Int -- leaf
          | Node Operation Tree Tree -- branch
           deriving (Eq, Show)
           
instance Show Expr where
  show (Const x) = show x
  show (e1 :+: e2) = "(" ++ show e1 ++ " + "++ show e2 ++ ")"
  show (e1 :*: e2) = "(" ++ show e1 ++ " * "++ show e2 ++ ")"           

evalExp :: Expr -> Int
evalExp (Const x) = x
evalExp( e1 :+: e2)= evalExp e1 + evalExp e2
evalExp( e1 :*: e2)= evalExp e1 * evalExp e2


exp1 = ((Const 2 :*: Const 3) :+: (Const 0 :*: Const 5))
exp2 = (Const 2 :*: (Const 3 :+: Const 4))
exp3 = (Const 4 :+: (Const 3 :*: Const 3))
exp4 = (((Const 1 :*: Const 2) :*: (Const 3 :+: Const 1)) :*: Const 2)
test11 = evalExp exp1 == 6
test12 = evalExp exp2 == 14
test13 = evalExp exp3 == 13
test14 = evalExp exp4 == 16
-------------------------------------------



evalArb :: Tree -> Int
evalArb (Lf x)=x
evalArb (Node op t1 t2)=
  let v1=evalArb t1
      v2=evalArb t2
  in case op of
    Add-> v1+v2
    Mult-> v1*v2


arb1 = Node Add (Node Mult (Lf 2) (Lf 3)) (Node Mult (Lf 0)(Lf 5))
arb2 = Node Mult (Lf 2) (Node Add (Lf 3)(Lf 4))
arb3 = Node Add (Lf 4) (Node Mult (Lf 3)(Lf 3))
arb4 = Node Mult (Node Mult (Node Mult (Lf 1) (Lf 2)) (Node Add (Lf 3)(Lf 1))) (Lf 2)

test21 = evalArb arb1 == 6
test22 = evalArb arb2 == 14
test23 = evalArb arb3 == 13
test24 = evalArb arb4 == 16


expToArb :: Expr -> Tree
expToArb (Const x)= (Lf x)
expToArb (exp1 :+: exp2)= Node Add(expToArb exp1)(expToArb exp2)
expToArb (exp1 :*: exp2)= Node Mult(expToArb exp1)(expToArb exp2)

data IntSearchTree value
  = Empty
  | BNode
      (IntSearchTree value)     -- elemente cu cheia mai mica
      Int                       -- cheia elementului
      (Maybe value)             -- valoarea elementului
      (IntSearchTree value)     -- elemente cu cheia mai mare
  
lookup' :: Int -> IntSearchTree value -> Maybe value
lookup' _ Empty = Nothing
lookup' k (BNode left key mv right)
  | k < key   = lookup' k left
  | k > key   = lookup' k right
  | otherwise = mv


keys ::  IntSearchTree value -> [Int]
keys Empty= []
keys (BNode st k mv dr)=
  keys st ++
  case mv of
    Just _ -> [k]
    Nothing -> []
  ++keys dr

values :: IntSearchTree value -> [value]
values Empty = []
values (BNode st _ mv dr) =
  values st ++
  case mv of
    Just v  -> [v]   
    Nothing -> []    
  ++ values dr


insert :: Int -> value -> IntSearchTree value -> IntSearchTree value
insert k v Empty = BNode Empty k (Just v) Empty
insert k v (BNode st key mv dr)
  | k < key   = BNode (insert k v st) key mv dr       
  | k > key   = BNode st key mv (insert k v dr)       
  | otherwise = BNode st key (Just v) dr             


delete :: Int -> IntSearchTree value -> IntSearchTree value
delete _ Empty = Empty
delete k (BNode st key mv dr)
  | k < key   = BNode (delete k st) key mv dr
  | k > key   = BNode st key mv (delete k dr)
  | otherwise = BNode st key Nothing dr  -- marchează ca șters


toList :: IntSearchTree value -> [(Int, value)]
toList Empty = []
toList (BNode st key mv dr) =
  toList st ++
  case mv of
    Just v  -> [(key, v)]
    Nothing -> []
  ++ toList dr

fromList :: [(Int, value)] -> IntSearchTree value
fromList = foldr (\(k,v) tree -> insert k v tree) Empty

printTree :: IntSearchTree value -> String
printTree Empty = ""
printTree (BNode st key _ dr) =
  let leftStr  = printTree st
      rightStr = printTree dr
      l = if null leftStr then "" else "(" ++ leftStr ++ ") "
      r = if null rightStr then "" else " (" ++ rightStr ++ ")"
  in l ++ show key ++ r


-- balance :: IntSearchTree value -> IntSearchTree value
-- balance = undefined
