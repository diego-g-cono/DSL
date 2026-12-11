module Main where

import System.Environment (getArgs)
import Parser (parseProgram)
import Eval1 (evalProgram, validateProgram)

main :: IO ()
main = do arg:_ <- getArgs
          run arg

run :: [Char] -> IO ()
run ifile = do
  s <- readFile ifile
  case parseProgram ifile s of
    Left parseErr -> putStrLn (show parseErr)
    Right t -> case validateProgram t of
      Left validationErr -> putStrLn validationErr
      Right _ -> do
        print (evalProgram t)
        putStrLn "Archivo izaje.tex generado con el grafo del sistema."
