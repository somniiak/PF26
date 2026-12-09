import qualified Data.Char as C

data StreamTrans i o a =
    Return a
    | ReadS (Maybe i -> StreamTrans i o a)
    | WriteS o (StreamTrans i o a)

toLower :: StreamTrans Char Char ()
toLower = ReadS $ \mc ->
    case mc of
        Nothing -> Return ()
        Just c -> WriteS (C.toLower c) toLower

listTrans :: StreamTrans i o a -> [i] -> ([o], a)
listTrans t is = case t of
    Return x ->
        ([], x)
    WriteS o c ->
        let (os, a) = listTrans c is in (o : os, a)
    ReadS f -> case is of
        [] -> listTrans (f Nothing) []
        i : is' -> listTrans (f (Just i)) is'
