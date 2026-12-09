data StreamTrans i o a =
    Return a
    | ReadS (Maybe i -> StreamTrans i o a)
    | WriteS o (StreamTrans i o a)

-- Zamiast wypisywać elementy na ekran, zapisujemy je na końcu listy `input`.
-- Kiedy transformator chce coś przeczytać, pobieramy pierwszy element tej listy.

runCycle :: StreamTrans a a b -> b
runCycle t =
    go t [] where
    
    go (Return x) _ = x

    go (WriteS x cont) input =
        go cont (input ++ [x])

    go (ReadS f) (x:xs) =
        go (f $ Just x) xs

    go (ReadS f) [] =
        go (f Nothing) []