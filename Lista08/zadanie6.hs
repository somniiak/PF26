data StreamTrans i o a =
    Return a
    | ReadS (Maybe i -> StreamTrans i o a)
    | WriteS o (StreamTrans i o a)

catchOutput :: StreamTrans i o a -> StreamTrans i b (a, [o])
catchOutput t =
    go t [] where

    go (Return x) acc =
        Return (x, reverse acc)

    go (WriteS x cont) acc =
        go cont (x : acc)

    go (ReadS f) acc =
        ReadS (\x -> go (f x) acc)
