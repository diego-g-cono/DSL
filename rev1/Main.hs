module Main where

import System.Environment (getArgs)
import Parser (parseProgram)
import Eval1 (evalProgram)

main :: IO ()
main = do arg:_ <- getArgs
          run arg

run :: [Char] -> IO ()
run ifile = do
  s <- readFile ifile
  case parseProgram ifile s of
    Left parseErr -> putStrLn (show parseErr)
    Right t       -> do print (evalProgram t)
                        putStrLn "Archivo izaje.tex generado con el grafo del sistema."
