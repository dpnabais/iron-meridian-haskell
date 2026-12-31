-- | A small deterministic generator and value noise, so a seed replays the same battle.
module Iron.Rng
  ( Rng (..), newRng, nextR, belowR, rangeR, chanceR, unitR, spreadR, hash2, noise, fbm
  , i2f, trunc, floorI, roundI, sinf, cosf, atan2f, expf, powf, exp2f
  , imin, imax, iclamp, sgn
  ) where

import Data.Bits
import Data.Word

newtype Rng = Rng {rngWord :: Word32} deriving (Eq, Show)

newRng :: Word32 -> Rng
newRng seed = Rng ((seed `xor` 0x9e3779b9) .|. 1)

nextR :: Rng -> (Word32, Rng)
nextR (Rng x0) = ((x3 * 0x9e3779b1) `shiftR` 1, Rng x3)
  where
    x1 = x0 `xor` (x0 `shiftL` 13)
    x2 = x1 `xor` (x1 `shiftR` 17)
    !x3 = x2 `xor` (x2 `shiftL` 5)

-- | Uniform in 0..n-1. A range of one or less draws nothing from the generator.
belowR :: Int -> Rng -> (Int, Rng)
belowR n r
  | n <= 1 = (0, r)
  | otherwise = let (v, r') = nextR r; !k = fromIntegral (v `rem` fromIntegral n) in (k, r')

-- | Uniform in a..b inclusive.
rangeR :: Int -> Int -> Rng -> (Int, Rng)
rangeR a b r = let (v, r') = belowR (b - a + 1) r; !k = a + v in (k, r')

chanceR :: Int -> Rng -> (Bool, Rng)
chanceR pct r = let (v, r') = belowR 100 r; !k = v < pct in (k, r')

-- | Uniform in 0..1.
unitR :: Rng -> (Float, Rng)
unitR r = let (v, r') = belowR 10000 r; !k = i2f v / 10000 in (k, r')

-- | Uniform in -k..k.
spreadR :: Float -> Rng -> (Float, Rng)
spreadR s r = let (v, r') = unitR r; !k = (v * 2 - 1) * s in (k, r')

hash2 :: Int -> Int -> Word32 -> Word32
hash2 x y seed = h3 `xor` (h3 `shiftR` 16)
  where
    !h1 = fromIntegral x * 0x27d4eb2d + fromIntegral y * 0x165667b1 + seed * 0x9e3779b1
    !h2 = (h1 `xor` (h1 `shiftR` 15)) * 0x85ebca6b
    !h3 = (h2 `xor` (h2 `shiftR` 13)) * 0xc2b2ae35

lattice :: Int -> Int -> Word32 -> Float
lattice x y seed = i2f (fromIntegral (hash2 x y seed .&. 0xffff)) / 65535

-- | Smooth value noise in 0..1; the lattice repeats every @per@ rows when that is not zero.
noise :: Float -> Float -> Int -> Word32 -> Float
noise x y per seed = p + (q - p) * sv
  where
    !xi = floorI x
    !yi = floorI y
    wrapY k = if per > 0 then ((k `rem` per) + per) `rem` per else k
    !ya = wrapY yi
    !yb = wrapY (yi + 1)
    !u = x - i2f xi
    !v = y - i2f yi
    !su = u * u * (3 - 2 * u)
    !sv = v * v * (3 - 2 * v)
    !a = lattice xi ya seed
    !b = lattice (xi + 1) ya seed
    !c = lattice xi yb seed
    !d = lattice (xi + 1) yb seed
    !p = a + (b - a) * su
    !q = c + (d - c) * su

-- | Four octaves of 'noise'; @per@ is the period of the first one.
fbm :: Float -> Float -> Int -> Word32 -> Float
fbm x y per seed =
  noise x y per seed * 0.52
    + noise (x * 2) (y * 2) (per * 2) (seed + 11) * 0.26
    + noise (x * 4) (y * 4) (per * 4) (seed + 23) * 0.14
    + noise (x * 8) (y * 8) (per * 8) (seed + 37) * 0.08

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

imin, imax :: Int -> Int -> Int
imin = min
imax = max

iclamp :: Int -> Int -> Int -> Int
iclamp a lo hi = max lo (min a hi)

sgn :: Int -> Int
sgn = signum
