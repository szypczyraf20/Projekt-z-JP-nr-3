module HaskLab.Audit
  ( Audit (..),
    tellAudit,
    runAudit,
    evalAudit,
    Reportable(..),
  )
where

data Audit a = Audit [String] a
  deriving (Show, Eq)

instance Functor Audit where
  fmap f (Audit messages value) = Audit messages (f value)

instance Applicative Audit where
  pure = Audit []
  Audit functionMessages f <*> Audit valueMessages value =
    Audit (functionMessages ++ valueMessages) (f value)

instance Monad Audit where
  return = pure
  Audit messages value >>= next =
    let Audit nextMessages result = next value
     in Audit (messages ++ nextMessages) result

tellAudit :: String -> Audit ()
tellAudit message = Audit [message] ()

runAudit :: Audit a -> (a, [String])
runAudit (Audit messages value) = (value, messages)

evalAudit :: Audit a -> a
evalAudit (Audit _ value) = value

class Reportable a where toReport :: a -> String


