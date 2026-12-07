import HaskLab.Audit (Reportable(..))


data QueryResult
  = List [Integer]
  | Count Int
  | Sum Integer
  | Max (Maybe Integer)
  deriving (Show, Eq)

instance Reportable QueryResult where
  toReport queryresult = case queryresult of
    List xs      -> "Result (list): " ++ show xs
    Count n      -> "Result (number): " ++ show n
    Sum s        -> "Result (sum): " ++ show s
    Max Nothing  -> "Result (maximum): none"
    Max (Just m) -> "Result (maximum): " ++ show m

