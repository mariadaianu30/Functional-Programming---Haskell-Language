import Data.List

myInt = 31415926535897932384626433832795028841971693993751058209749445923

double :: Integer -> Integer
double x = x+x

--maxim :: Integer -> Integer -> Integer
maxim x y = if (x > y)
               then x
          else y

max3 x y z = let
             u = maxim x y
             in (maxim  u z)

maxim3 x y z= if(x>y && x>z)
                then x
            else if(y>x && y>z)
                then y
                else z
maxim3d x y z = let u = (maxim x y) in (maxim u z)

maxim4 x y z w= let u= (maxim3 x y z) in (maxim u w)

max4 x y z w = if(x>y && x>z && x>w)
                then x
            else if (y>x && y>z && y>w)
                then y
            else if (z>x && z>y && z>w)
                then z
            else w

max4verif x y z w= let u=(maxim4 x y z w) in
                    if(u>=x && u>=y && u>=z && u>=w)
                        then "Adevarat!!"
                    else "Functie proasta!!"

sump x y= x*x+y*y

paritate:: Integer -> String
paritate x= let u=(mod x 2) in
            if(u==0)
                then "par"
        else "impar"

factorial x= if(x-1/=0)
            then x*factorial (x-1)
            else 1

dublu x y= if (x> 2*y)
            then "true"
        else "false"

maxlist:: (Ord a)=>[a]-> a
maxlist[]=error "Eroare"
maxlist[x]= x
maxlist(x:xs)= maxim x (maxlist xs)

poly:: Double->Double->Double->Double->Double
poly a b c x= a*x*x+b*x+c


eeny :: Integer -> String
eeny x = if(even x)
    then "eeny"
    else "meeny"

fizzbuzz :: Integer -> String
fizzbuzz x= if( mod x 5==0 && mod x 3==0)
        then "FizzBuzz"
    else if(mod x 5==0)
        then "Buzz"
    else if(mod x 3==0)
        then "Fizz"
    else ""

fizzbuzz1:: Integer-> String
fizzbuzz1 x
    | mod x 5==0 && mod x 3==0   ="FizzBuzz"
    | mod x 5==0                 ="Buzz"
    | mod x 3==0                 ="Fizz"

fibonacciCazuri :: Integer -> Integer
fibonacciCazuri n
    | n < 2     = n
    | otherwise = fibonacciCazuri (n - 1) + fibonacciCazuri (n - 2)
    
fibonacciEcuational :: Integer -> Integer
fibonacciEcuational 0 = 0
fibonacciEcuational 1 = 1
fibonacciEcuational n =
    fibonacciEcuational (n - 1) + fibonacciEcuational (n - 2)
    
tribonacciCazuri :: Integer -> Integer
tribonacciCazuri n 
    | n<=2      =1
    | n==3       =2
    | otherwise = tribonacciCazuri(n-1)+tribonacciCazuri(n-2)+tribonacciCazuri(n-3)

tribonacciEcuational:: Integer-> Integer
tribonacciEcuational 1=1
tribonacciEcuational 2=1
tribonacciEcuational 3=2
tribonacciEcuational n=
    tribonacciEcuational (n-1)+tribonacciEcuational (n-2)+tribonacciEcuational (n-3)


binomial :: Integer -> Integer -> Integer
binomial n 0=1
binomial 0 k =0
binomial n k= binomial(n-1) k + binomial (n-1) (k-1)
