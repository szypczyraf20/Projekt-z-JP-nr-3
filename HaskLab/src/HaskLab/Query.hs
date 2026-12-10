module HaskLab.Query where


import HaskLab.Audit (Audit, tellAudit, Reportable(..))
import HaskLab.Engine (isPrime, isPalindromeBase, isHarshad, collatzLength, primes, fibonacci)
import qualified Data.List as L
import Text.Read (readMaybe)

-- Idiomatyczne, całkowicie bezpieczne parsowanie liczb z pakietu base:
parseInteger :: String -> Either String Integer
parseInteger s = case readMaybe s of
    Just n  -> Right n
    Nothing -> Left ("Niepoprawna liczba calkowita: " ++ s)

parseNonNegInt :: String -> Either String Int
parseNonNegInt s = case readMaybe s of
    Just n | n >= 0 -> Right n
    _               -> Left ("Wymagana nieujemna liczba typu Int: " ++ s)

-- Zwięzłe parsowanie źródła po pierwszym słowie agregacji (<agg>):
parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : kStr : sStr : rest) = do
    k  <- parseNonNegInt kStr
    sk <- parseStreamKind sStr
    return (StreamTake k sk, rest)
parseSource ("upto" : limStr : sStr : rest) = do
    lim <- parseInteger limStr
    sk  <- parseStreamKind sStr
    return (StreamTakeWhile lim sk, rest)
parseSource _ = Left "Uzycie: <list|count|sum|max> <take k s | upto lim s> [ONP]"

-- Stosowy parser ONP (b to prawy operand, a to lewy):
parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [res] = Right res
parseRpn [] _     = Left "Niepoprawne wyrazenie ONP (zla liczba operatorow lub operandow)."
parseRpn ("NOT" : ts) (a : st)     = parseRpn ts (Not a : st)
parseRpn ("AND" : ts) (b : a : st) = parseRpn ts (And a b : st)
parseRpn ("OR"  : ts) (b : a : st) = parseRpn ts (Or a b : st)
parseRpn (op : _) _ | op `elem` ["NOT", "AND", "OR"] =
    Left ("Niepoprawne wyrazenie ONP (za malo argumentow dla operatora " ++ op ++ ").")
parseRpn (tok : ts) st             = parseAtom tok ts st

-- Jednokrotna kompilacja drzewa AST do domknięcia (Integer -> Bool):
compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred p)   = compilePred p
compileFilter (Not e)    = not . compileFilter e
compileFilter (And a b)  = let fa = compileFilter a; fb = compileFilter b in \x -> fa x && fb x
compileFilter (Or a b)   = let fa = compileFilter a; fb = compileFilter b in \x -> fa x || fb x


data StreamKind = StreamPrimes | StreamFib | StreamNat deriving (Show, Eq)

parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right StreamPrimes
parseStreamKind "fib"    = Right StreamFib
parseStreamKind "nat"    = Right StreamNat
parseStreamKind other    = Left ("Nieznany strumien: " ++ other ++ " (dozwolone: primes, fib, nat)")

data StreamSource = StreamTake Int StreamKind | StreamTakeWhile Integer StreamKind deriving (Show, Eq)

data Aggregation = AggList | AggCount | AggSum | AggMax deriving (Show, Eq)

parseAggregation :: String -> Either String Aggregation
parseAggregation "list" = Right AggList
parseAggregation "count" = Right AggCount
parseAggregation "sum" = Right AggSum
parseAggregation "max" = Right AggMax
parseAggregation other = Left ("Nieznana agregacja: " ++ other ++ " (dozwolone: list, count, sum i max)")

data FilterExpr
  = AlwaysTrue
  | Pred Predicate
  | Not FilterExpr
  | And FilterExpr FilterExpr
  | Or FilterExpr FilterExpr
  deriving (Show, Eq)

data Query = Query { 
  queryAggregation :: Aggregation, 
  queryStreamSource :: StreamSource, 
  queryFilterExpr :: FilterExpr 
  } deriving (Show, Eq)


data QueryResult
  = ResultList [Integer]
  | ResultCount Int
  | ResultSum Integer
  | ResultMax (Maybe Integer)
  deriving (Show, Eq)

instance Reportable QueryResult where
  toReport qresult = case qresult of
    ResultList xs      -> "Wynik (list): " ++ show xs
    ResultCount n      -> "Wynik (count): " ++ show n
    ResultSum s        -> "Wynik (sum): " ++ show s
    ResultMax Nothing  -> "Wynik (maximum): none"
    ResultMax (Just m) -> "Wynik (maximum): " ++ show m

data Command
  = CmdQuery Query
  | CmdAnalyze Integer
  | CmdCollatz Integer
  | CmdTrace Bool
  | CmdHelp
  | CmdQuit
  deriving (Show, Eq)

parseCommand :: String -> Either String Command
parseCommand input = case words input of
  [] -> Left "Puste polecenie"
  -- nowe polecenia REPL
  [":trace", "on"] -> Right (CmdTrace True)
  [":trace", "off"] -> Right (CmdTrace False)
  [":help"] -> Right CmdHelp
  [":quit"] -> Right CmdQuit
  ":trace" : _ -> Left "Uzycie: :trace on | :trace off"
  ":help" : _ -> Left "Uzycie: :help"
  ":quit" : _ -> Left "Uzycie: :quit"
  ["collatz", nStr] -> CmdCollatz <$> parseInteger nStr
  ["analyze", nStr] -> case parseInteger nStr of
    Right n  -> Right (CmdAnalyze n)
    Left err -> Left err
  "analyze" : _ -> Left "Uzycie: analyze <liczba>"
  "collatz" : _ -> Left "Uzycie: collatz <liczba>"
  toks -> fmap CmdQuery (parseQuery toks)

parseQuery :: [String] -> Either String Query
parseQuery (aggStr : restAfterAgg) = do
  agg            <- parseAggregation aggStr
  (src, rpnToks) <- parseSource restAfterAgg
  expr           <- if null rpnToks
                      then return AlwaysTrue
                      else parseRpn rpnToks []
  return (Query agg src expr)
parseQuery _ = Left "Nieprawidlowy format Query"

data Predicate
  = PredPrime
  | PredPalindrome Integer
  | PredMod Integer Integer
  | PredHarshad
  | PredCollatzLonger Integer
  deriving (Show, Eq)


parseAtom :: String -> [String] -> [FilterExpr] -> Either String FilterExpr
parseAtom "prime" ts st =
  parseRpn ts (Pred PredPrime : st)
parseAtom "palindrome" (bStr : ts') st = do
  b <- parseInteger bStr
  parseRpn ts' (Pred (PredPalindrome b) : st)
parseAtom "palindrome" _ _ =
  Left "Niepoprawne uzycie palindrome (oczekiwano: palindrome <b>)"
parseAtom "mod" (mStr : rStr : ts') st = do
  m <- parseInteger mStr
  r <- parseInteger rStr
  parseRpn ts' (Pred (PredMod m r) : st)
parseAtom "mod" _ _ =
  Left "Niepoprawne uzycie mod (oczekiwano: mod <m> <r>)"
-- harshad i collatz>
parseAtom "harshad" ts st =
  parseRpn ts (Pred PredHarshad : st)
parseAtom "collatz>" (kStr : ts') st = do
  k <- parseInteger kStr
  parseRpn ts' (Pred (PredCollatzLonger k) : st)
parseAtom "collatz>" _ _ =
  Left "Niepoprawne uzycie collatz> (oczekiwano: collatz> <k>)"
parseAtom other _ _ =
  Left ("Nieznany token lub predykat w ONP: " ++ other)

compilePred :: Predicate -> (Integer -> Bool)
compilePred PredPrime        = isPrime
compilePred (PredPalindrome b) = \x -> isPalindromeBase b x
compilePred (PredMod m r)    = \x -> m /= 0 && x `mod` m == r
compilePred PredHarshad = isHarshad
compilePred (PredCollatzLonger k) =
  \x -> maybe False (> k) (collatzLength x)


evalQuery :: Query -> Audit QueryResult
evalQuery q = do
  tellAudit ("Rozpoczynam zapytanie: " ++ show (queryAggregation q))
  let p = compileFilter (queryFilterExpr q)
  xs <- case queryStreamSource q of
    StreamTake k kind -> do
      tellAudit ("Strumien " ++ show kind ++ ", take " ++ show k)
      return (take k (filter p (streamByKind kind)))
    StreamTakeWhile lim kind -> do
      tellAudit ("Strumien " ++ show kind ++ ", upto " ++ show lim)
      return (filter p (takeWhile (<= lim) (streamByKind kind)))
  tellAudit ("Liczba dopasowanych elementow: " ++ show (length xs))
  aggregateResult (queryAggregation q) xs


streamByKind :: StreamKind -> [Integer]
streamByKind StreamPrimes = primes
streamByKind StreamFib    = fibonacci
streamByKind StreamNat    = [0 ..] 

aggregateResult :: Aggregation -> [Integer] -> Audit QueryResult
aggregateResult AggList xs =
  return (ResultList xs)
aggregateResult AggCount xs = do
  let c = L.foldl' (\acc _ -> acc + 1) (0 :: Int) xs
  return (ResultCount c)
aggregateResult AggSum xs = do
  let s = L.foldl' (\acc x -> acc + x) 0 xs
  return (ResultSum s)
aggregateResult AggMax xs = do
  let step Nothing  x = Just x
      step (Just currMax) x = Just (max currMax x)
      m = L.foldl' step Nothing xs
  return (ResultMax m)