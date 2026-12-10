module HaskLab.Engine where
import HaskLab.Audit (Audit, tellAudit, Reportable(..))

-- kod z rozdz. 12.2–12.3 Instrukcji Laboratoryjnej mnie potrzebny, ale nwm czy tak ma zostać wszysko, potrzebuje na pewno pierwszy wiersz

data NumberClass = Deficient | Perfect | Abundant deriving (Show, Eq)

classifyNumber :: Integer -> NumberClass
classifyNumber n = case compare (aliquotSum n) n of
  LT -> Deficient
  EQ -> Perfect
  GT -> Abundant

isAbundant :: Integer -> Bool
isAbundant n = n > 0 && aliquotSum n > n

-- Sprawdzenie, czy liczba a tworzy parę zaprzyjaźnioną (zwraca Just b lub Nothing)
amicablePartner :: Integer -> Maybe Integer
amicablePartner a
  | a <= 1 = Nothing
  | b /= a && b > 1 && aliquotSum b == a = Just b
  | otherwise = Nothing
  where
    b = aliquotSum a

-- Przykłady:
-- take 6 (filter isAbundant [1..]) ==> [12,18,20,24,30,36]
-- amicablePartner 220              ==> Just 284
-- amicablePartner 284              ==> Just 220

-- koniec kodu z instrukcji


data NumberProfile = NumberProfile
  { number_value :: Integer,
    number_class :: NumberClass,
    factors :: [(Integer, Integer)],
    palindrom_10dec :: Bool,
    palindrom_2bin :: Bool
  }
  deriving (Show, Eq)

instance Reportable NumberProfile where
  toReport nrProfile =
    "Number: "
      ++ show (number_value nrProfile)
      ++ "    Class: "
      ++ show (number_class nrProfile)
      ++ "    Factors: "
      ++ show (factors nrProfile)
      ++ "    Decimal palindrom : "
      ++ show (palindrom_10dec nrProfile)
      ++ "    Binary palindrom : "
      ++ show (palindrom_2bin nrProfile)
      

data CollatzResult = CollatzResult
  { crStart :: Integer,
    crLength :: Int,
    crMax :: Integer
  }
  deriving (Show, Eq)

instance Reportable CollatzResult where
  toReport cr =
    "Collatz("
      ++ show (crStart cr)
      ++ "): length = "
      ++ show (crLength cr)
      ++ ", max = "
      ++ show (crMax cr)

isHarshad :: Integer -> Bool
isHarshad n =
  n > 0 && n `mod` sum (toDigitsBase 10 n) == 0

collatzLength :: Integer -> Maybe Integer
collatzLength n
  | n < 1 = Nothing
  | otherwise = Just (go n 1)
  where
    go 1 steps = steps
    go current steps = go (next current) (steps + 1)

    next current
      | even current = current `div` 2
      | otherwise = 3 * current + 1

collatzAudit :: Integer -> Either String (Audit CollatzResult)
collatzAudit n
  | n < 1 = Left "Polecenie collatz wymaga liczby naturalnej n >= 1."
  | otherwise = Right (go n 0 n)
  where
    go current steps highest = do
      if current == 1
        then return (CollatzResult n (steps + 1) highest)
        else
          let next = if even current then current `div` 2 else 3 * current + 1
           in go next (steps + 1) (max highest next)

-- Wszystkie dzielniki dodatnie liczby n (posortowane rosnąco, bez duplikatów)
divisors :: Integer -> [Integer]
divisors n
  | n <= 0 = []
  | otherwise = small ++ reverse large
  where
    small = [d | d <- takeWhile (\x -> x * x <= n) [1 ..], n `mod` d == 0]
    large = [n `div` d | d <- small, d * d /= n]

-- Dzielniki właściwe liczby n (wszystkie dzielniki ostro mniejsze od n)
properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

-- Suma dzielników właściwych s(n) = sigma(n) - n (tzw. suma alikwotowa)
aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

-- Wydajny, nieskończony strumień liczb pierwszych w czystym Prelude
primes :: [Integer]
primes = 2 : 3 : filter isPrimeByStream [5, 7 ..]
  where
    isPrimeByStream n =
      all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

isPrime :: Integer -> Bool
isPrime n
  | n < 2 = False
  | n == 2 || n == 3 = True
  | even n || n `mod` 3 == 0 = False
  | otherwise = go 5
  where
    go d
      | d * d > n = True
      | n `mod` d == 0 || n `mod` (d + 2) == 0 = False
      | otherwise = go (d + 6)

-- Rozkład liczby n na listę par (czynnik pierwszy, wykładnik)
primeFactors :: Integer -> [(Integer, Int)]
primeFactors n
  | n < 2 = []
  | otherwise = go n primes
  where
    go 1 _ = []
    go m (p : restPs)
      | p * p > m = [(m, 1)]
      | m `mod` p == 0 =
          let (e, m') = stripFactor m p 0
           in (p, e) : go m' restPs
      | otherwise = go m restPs
    go _ [] = []

    stripFactor m p acc
      | m `mod` p == 0 = stripFactor (m `div` p) p (acc + 1)
      | otherwise = (acc, m)

-- Rozkład liczby n >= 0 na listę cyfr w systemie o podstawie b (od najbardziej znaczącej)
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
  | b < 2 = error "Podstawa systemu musi wynosic co najmniej 2"
  | n == 0 = [0]
  | otherwise = reverse (go n)
  where
    go 0 = []
    go m = let (q, r) = m `divMod` b in r : go q

-- Złożenie listy cyfr do liczby (schemat Hornera)
fromDigitsBase :: Integer -> [Integer] -> Integer
fromDigitsBase b = go 0
  where
    go acc [] = acc
    go acc (d : ds) = acc `seq` go (acc * b + d) ds

-- Czy liczba jest palindromem w systemie o podstawie b?
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds

-- Kontrliczba (odwrócenie cyfr w systemie dziesiętnym; zera wiodące znikają automatycznie)
reverseNumber :: Integer -> Integer
reverseNumber = fromDigitsBase 10 . reverse . toDigitsBase 10

-- Wszystkie cykliczne rotacje listy (przydatne m.in. dla liczb pierwszych kołowych)
rotations :: [a] -> [[a]]
rotations xs = take (length xs) (iterate rotateOne xs)
  where
    rotateOne [] = []
    rotateOne (y : ys) = ys ++ [y]

-- Sprawdzenie monotoniczności ciągu (niemalejący lub nierosnący)
isMonotonic :: (Ord a) => [a] -> Bool
isMonotonic xs = nonDecreasing xs || nonIncreasing xs
  where
    nonDecreasing ys = and (zipWith (<=) ys (drop 1 ys))
    nonIncreasing ys = and (zipWith (>=) ys (drop 1 ys))

fibonacci :: [Integer]
fibonacci = 1 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)

analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  tellAudit ("Rozpoczynam profilowanie liczby: " ++ show n)
  let cls  = classifyNumber n
      fcts = [(p, toInteger e) | (p, e) <- primeFactors n]
      p10  = isPalindromeBase 10 n
      p2   = isPalindromeBase 2 n
  let profile = NumberProfile
        { number_value    = n
        , number_class    = cls
        , factors         = fcts
        , palindrom_10dec = p10
        , palindrom_2bin  = p2
        }
  tellAudit "Zakonczono profilowanie liczby"
  return profile

