import qualified Data.Char as C
import System.IO (isEOF)

{-
i: typ elementów wejścia (input)
o: typ elementów wyjścia (output)
a: typ wyniku całego obliczenia

Return a   : koniec, wynik to a
ReadS f    : spróbuj czytać; f dostaje Just x (przeczytano x) albo Nothing (koniec wejścia) i mówi, co robić dalej
WriteS o c : wypisz o, potem wykonaj c

 -}

data StreamTrans i o a =
    Return a
    | ReadS (Maybe i -> StreamTrans i o a)
    | WriteS o (StreamTrans i o a)

toLower :: StreamTrans Char Char ()
toLower = ReadS $ \mc ->
    case mc of
        Nothing -> Return ()
        Just c -> WriteS (C.toLower c) toLower

runIOStreamTrans :: StreamTrans Char Char a -> IO a
runIOStreamTrans st = case st of
    Return x -> return x
    WriteS o c -> putChar o >> runIOStreamTrans c
    ReadS f -> do
        eof <- isEOF
        if eof then
            runIOStreamTrans (f Nothing)
        else do
            c <- getChar
            runIOStreamTrans (f (Just c))

main :: IO ()
main = runIOStreamTrans toLower