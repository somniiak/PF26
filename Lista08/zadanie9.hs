module StreamTrans where

import Control.Monad (ap)

data StreamTrans i o a =
    Return a
    | ReadS (Maybe i -> StreamTrans i o a)
    | WriteS o (StreamTrans i o a)

instance Functor (StreamTrans i o) where
    fmap f (Return a)   = Return $ f a
    fmap f (ReadS g)    = ReadS $ fmap f . g
    fmap f (WriteS o c) = WriteS o $ fmap f c

instance Applicative (StreamTrans i o) where
    pure = Return
    (<*>) = ap

instance Monad (StreamTrans i o) where
    Return a   >>= f = f a
    ReadS g    >>= f = ReadS $ (>>= f) . g
    WriteS o c >>= f = WriteS o (c >>= f)
