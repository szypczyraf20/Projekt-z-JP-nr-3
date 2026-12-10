module Main where

import HaskLab.Audit (Audit, Reportable(..), runAudit)
import HaskLab.Engine (analyzeNumber, collatzAudit)
import HaskLab.Query
  ( Command(..),
    evalQuery,
    parseCommand
  )
import System.IO (hFlush, isEOF, stdout)

main :: IO ()
main = replLoop False

replLoop :: Bool -> IO ()
replLoop traceOn = do
  endOfInput <- isEOF
  if endOfInput
    then return ()
    else do
      putStr "hasklab> "
      hFlush stdout
      input <- getLine
      case parseCommand input of
        Left err -> do
          putStrLn ("[BLAD] " ++ err)
          replLoop traceOn
        Right command -> handleCommand traceOn command

handleCommand :: Bool -> Command -> IO ()
handleCommand traceOn command = case command of
  CmdQuery query -> do
    printAudited traceOn (evalQuery query)
    replLoop traceOn
  CmdAnalyze n -> do
    printAudited traceOn (analyzeNumber n)
    replLoop traceOn
  CmdCollatz n -> case collatzAudit n of
    Left err -> do
      putStrLn ("[BLAD] " ++ err)
      replLoop traceOn
    Right audit -> do
      printAudited traceOn audit
      replLoop traceOn
  CmdTrace enabled -> do
    putStrLn ("[INFO] Audit trace " ++ if enabled then "on" else "off")
    replLoop enabled
  CmdHelp -> do
    putStrLn "Polecenia: list|count|sum|max <take k|upto lim> <primes|fib|nat> [ONP]"
    putStrLn "           analyze <n> | collatz <n> | :trace on|off | :help | :quit"
    putStrLn "Predykaty ONP: prime, palindrome <b>, mod <m> <r>, harshad, collatz> <k>, NOT, AND, OR"
    replLoop traceOn
  CmdQuit -> return ()

printAudited :: Reportable a => Bool -> Audit a -> IO ()
printAudited traceOn audit = do
  let (result, messages) = runAudit audit
  if traceOn
    then mapM_ putStrLn messages
    else return ()
  putStrLn (toReport result)
