import HaskLab.Audit (Audit, Reportable(..), tellAudit)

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
    | a <= 1                               = Nothing
    | b /= a && b > 1 && aliquotSum b == a = Just b
    | otherwise                            = Nothing
  where
    b = aliquotSum a

-- Przykłady:
-- take 6 (filter isAbundant [1..]) ==> [12,18,20,24,30,36]
-- amicablePartner 220              ==> Just 284
-- amicablePartner 284              ==> Just 220






-- koniec kodu z instrukcji







data NumberProfile = NumberProfile
  { number_value   :: Integer, 
    number_class :: NumberClass,
    factors ::  [(Integer, Integer)],
    palindrom_10dec ::  bool,
    palindrom_2bin  ::  bool
  } deriving (Show, Eq)

instance Reportable NumberProfile where
  toReport NrProfile =
    "Number: " ++ show (number_value NrProfile)
      ++ "    Class: " ++ show (number_class NrProfile)
      ++ "    Factors: " ++ show (factors NrProfile)
      ++ "    Decimal palindrom : " ++ show (palindrom_10dec nNrProfile) 
      ++ "    Binary palindrom" ++ show (palindrom_2bin NrProfile)


data CollatzResult = CollatzResult
  { crStart  :: Integer
  , crLength :: Int
  , crMax    :: Integer
  } deriving (Show, Eq)

instance Reportable CollatzResult where
  toReport cr =
    "Collatz(" ++ show (crStart cr) ++ "): lenfth = " ++ show (crLength cr)
      ++ ", max = " ++ show (crMax cr)