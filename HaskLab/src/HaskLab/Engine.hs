import HaskLab.Audit (Audit, evalAudit, tellAudit)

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
class Reportable a where
  toReport :: a -> String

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
      ++ "    Binary palindrom"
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
      ++ "): lenfth = "
      ++ show (crLength cr)
      ++ ", max = "
      ++ show (crMax cr)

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
    go m ps@(p : restPs)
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

-- analyzeNumber :: Integer -> Audit NumberProfile
-- analyzeNumber n = do
-- aud1 <- tellAudit "Rozpoczynanie obliczen... "

-- aud2 <- tellAudit "Klasyfikacja liczby: " classifyNumber aud1
-- aud3 <- tellAudit "Czynniki pierwsze" primeFactors aud2
-- aud4 <- tellAudit "Sprawdzenie palindromowosci base 10" isPalindromeBase 10 n aud3
-- aud5 <- tellAudit "Sprawdzenie palindromowosci base 2" isPalindromeBase 2 n aud4

-- nprofile <- NumberProfile {number_value = aud1, number_class = aud2, factors = aud3, palindrom_10dec = aud4, palindrom_2bin = aud5}

-- evalAudit aud1

-- tellAudit "test" NumberProfile {number_value = n, number_class = Perfect, factors = [1, 2], palindrom_10dec = True, palindrom_2bin = True}
--
-- tellAudit "Profilowanie: " NumberProfile toReport nprofile

