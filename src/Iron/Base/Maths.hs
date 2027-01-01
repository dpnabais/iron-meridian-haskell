-- | Small numeric helpers and counting loops, shared by every layer.
module Iron.Base.Maths
  ( i2f, trunc, floorI, roundI, sinf, cosf, atan2f, expf, powf, exp2f, iclamp, sgn
  , range, upto
  ) where

import Control.Monad

-- | @range a b f@ runs @f@ for a..b-1; @upto a b@ includes b.
range, upto :: Monad m => Int -> Int -> (Int -> m ()) -> m ()
range a b f = go a
  where
    go !i = when (i < b) (f i >> go (i + 1))
{-# INLINE range #-}
upto a b = range a (b + 1)
{-# INLINE upto #-}

i2f :: Int -> Float
i2f = fromIntegral
{-# INLINE i2f #-}

trunc :: Float -> Int
trunc = truncate
{-# INLINE trunc #-}

floorI :: Float -> Int
floorI x = let t = truncate x :: Int in if i2f t > x then t - 1 else t
{-# INLINE floorI #-}

-- | Rounds halves away from zero ('round' would go to the even neighbour).
roundI :: Float -> Int
roundI x
  | i2f t == x = t
  | abs (x - i2f t) >= 0.5 = if x < 0 then t - 1 else t + 1
  | otherwise = t
  where
    t = truncate x :: Int
{-# INLINE roundI #-}

sinf, cosf, expf :: Float -> Float
sinf = sin
cosf = cos
expf = exp

powf :: Float -> Float -> Float
powf = (**)

foreign import ccall unsafe "math.h atan2f" atan2f :: Float -> Float -> Float

foreign import ccall unsafe "math.h exp2f" exp2f :: Float -> Float

iclamp :: Int -> Int -> Int -> Int
iclamp a lo hi = max lo (min a hi)

sgn :: Int -> Int
sgn = signum
