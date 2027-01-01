-- | Sprites, and the height-field modeller that sculpts them from simple solids.
module Iron.Draw.Model
  ( Sprite (..), emptySprite, spriteFrom, paintSprite, at, blit, blitC, shadow, blitMix
  , Shape, ell, slab, pair, wing, limb, model
  ) where

import Control.Monad
import Control.Monad.ST
import Data.Array.Unboxed hiding (range)
import Data.Array.ST hiding (range)
import Data.Bits
import Data.Word
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Draw.Canvas

-- | Pixel 0 is transparent; the others carry 0xff in the top byte.
data Sprite = Sprite {sprW, sprH :: !Int, sprPx :: !(UArray Int Word32)}

emptySprite :: Int -> Int -> Sprite
emptySprite w h = Sprite w h (listArray (0, w * h - 1) (repeat 0))

-- | Builds a sprite from a function giving each pixel, or Nothing for transparent.
spriteFrom :: Int -> Int -> (Int -> Int -> Maybe Color) -> Sprite
spriteFrom w h f = Sprite w h $ runSTUArray $ do
  a <- newArray (0, w * h - 1) 0
  rangeST 0 h $ \y -> rangeST 0 w $ \x ->
    forM_ (f x y) $ \c -> writeArray a (y * w + x) (c .|. 0xff000000)
  pure a

-- | Paints extra pixels over a sprite, in order; those outside it are dropped.
paintSprite :: [(Int, Int, Color)] -> Sprite -> Sprite
paintSprite dots s = s {sprPx = sprPx s // [(y * w + x, c .|. 0xff000000) | (x, y, c) <- dots, x >= 0, y >= 0, x < w, y < sprH s]}
  where
    w = sprW s

at :: Sprite -> Int -> Int -> Word32
at s x y
  | x >= 0 && y >= 0 && x < sprW s && y < sprH s = sprPx s ! (y * sprW s + x)
  | otherwise = 0
{-# INLINE at #-}

-- | Visits the opaque pixels.
eachPixel :: Sprite -> (Int -> Int -> Color -> Paint ()) -> Paint ()
eachPixel s f = range 0 (sprH s) $ \j -> range 0 (sprW s) $ \i -> do
  let !p = sprPx s ! (j * sprW s + i)
  when (p /= 0) (f i j (p .&. 0xffffff))
{-# INLINE eachPixel #-}

blit :: Canvas -> Sprite -> Int -> Int -> Paint ()
blit c s x y = eachPixel s $ \i j p -> dot c (x + i) (y + j) p

-- | A centred blit, tinted by flash/256.
blitC :: Canvas -> Sprite -> Int -> Int -> Color -> Int -> Paint ()
blitC c s cx cy tint flash
  | flash > 0 = eachPixel s $ \i j p -> dot c (x + i) (y + j) (mix p tint flash)
  | otherwise = blit c s x y
  where
    x = cx - sprW s `quot` 2
    y = cy - sprH s `quot` 2

-- | The sprite's silhouette blended toward a colour.
shadow :: Canvas -> Sprite -> Int -> Int -> Color -> Int -> Paint ()
shadow c s x y col t = eachPixel s $ \i j _ -> dotMix c (x + i) (y + j) col t

blitMix :: Canvas -> Sprite -> Int -> Int -> Int -> Paint ()
blitMix c s x y t = eachPixel s $ \i j p -> dotMix c (x + i) (y + j) p t

-- Modelling -----------------------------------------------------------------

-- | Supersampling factor.
ss :: Int
ss = 3

data Field s = Field {fW, fH :: !Int, fZ :: !(STUArray s Int Float), fCol :: !(STUArray s Int Word32)}

-- | A solid that can be pressed into a height field. Shapes combine with '<>'.
newtype Shape = Shape (forall s. Field s -> ST s ())

instance Semigroup Shape where
  Shape a <> Shape b = Shape (\f -> a f >> b f)

instance Monoid Shape where
  mempty = Shape (\_ -> pure ())

rangeST :: Int -> Int -> (Int -> ST s ()) -> ST s ()
rangeST a b f = go a
  where
    go !i = when (i < b) (f i >> go (i + 1))
{-# INLINE rangeST #-}

put :: Field s -> Int -> Int -> Float -> Color -> ST s ()
put f i j z c = do
  let !k = j * fW f * ss + i
  old <- readArray (fZ f) k
  when (z > old) $ writeArray (fZ f) k z >> writeArray (fCol f) k c
{-# INLINE put #-}

-- | An ellipsoid centred at (x, y), its middle at depth z0 and bulging r toward the viewer.
ell :: Float -> Float -> Float -> Float -> Float -> Float -> Color -> Shape
ell x y rx ry z0 r c = Shape $ \f -> do
  let k = i2f ss
      !cx = (x + i2f (fW f) / 2) * k
      !cy = (y + i2f (fH f) / 2) * k
      !ax = rx * k
      !ay = ry * k
  rangeST (max (trunc (cy - ay)) 0) (min (trunc (cy + ay) + 2) (fH f * ss)) $ \j ->
    rangeST (max (trunc (cx - ax)) 0) (min (trunc (cx + ax) + 2) (fW f * ss)) $ \i -> do
      let !u = (i2f i + 0.5 - cx) / ax
          !v = (i2f j + 0.5 - cy) / ay
          !d = u * u + v * v
      when (d < 1) $ put f i j (z0 + r * sqrt (1 - d)) c

-- | A bevelled trapezoid: half-widths wa at ya and wb at yb, sheared so the bottom shifts by sh.
slab :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Color -> Shape
slab x ya yb wa wb sh z0 r bev c = Shape $ \f -> do
  let k = i2f ss
      !ox = i2f (fW f) / 2
      !oy = i2f (fH f) / 2
  rangeST (max (trunc ((ya + oy) * k)) 0) (min (trunc ((yb + oy) * k)) (fH f * ss)) $ \j -> do
    let !yy = (i2f j + 0.5) / k - oy
        !t = (yy - ya) / (yb - ya)
        !hw = wa + (wb - wa) * t
        !cx = x + sh * t
    rangeST 0 (fW f * ss) $ \i -> do
      let !xx = (i2f i + 0.5) / k - ox
          !e = hw - abs (xx - cx)
      when (e > 0) $ do
        let !d = min (min e (yy - ya)) (yb - yy)
            !q = min (d / bev) 1
        put f i j (z0 + r * sqrt (1 - (1 - q) * (1 - q))) c

-- | An ellipsoid on both sides at once.
pair :: Float -> Float -> Float -> Float -> Float -> Float -> Color -> Shape
pair x y rx ry z0 r c = ell x y rx ry z0 r c <> ell (0 - x) y rx ry z0 r c

-- | A slab on both sides at once.
wing :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Float -> Color -> Shape
wing x ya yb wa wb sh z0 r bev c = slab x ya yb wa wb sh z0 r bev c <> slab (0 - x) ya yb wa wb (0 - sh) z0 r bev c

-- | A round limb between two points.
limb :: (Float, Float, Float) -> (Float, Float, Float) -> Float -> Color -> Shape
limb (xa, ya, za) (xb, yb, zb) r c =
  mconcat [ell (xa + (xb - xa) * t) (ya + (yb - ya) * t) r r (za + (zb - za) * t) r c | i <- [0 .. 7], let t = i2f i / 7]

-- | Sculpts the shape, lights it from the upper left and shrinks it to a sprite.
model :: Int -> Int -> Bool -> Shape -> Sprite
model w h outlined (Shape build) = if outlined then outline s else s
  where
    s = spriteFrom w h pixel
    ww = w * ss
    hh = h * ss
    (zs, cols) = runST $ do
      z <- newArray (0, ww * hh - 1) (-1000)
      col <- newArray (0, ww * hh - 1) 0
      build (Field w h z col)
      z' <- freeze z
      col' <- freeze col
      pure (z' :: UArray Int Float, col' :: UArray Int Word32)
    pixel x y = go 0 0 (0 :: Int) 0 0 0
      where
        go !si !sj !n !r !g !b
          | sj == ss = if n >= 4 then Just (rgb (r `quot` n) (g `quot` n) (b `quot` n)) else Nothing
          | si == ss = go 0 (sj + 1) n r g b
          | z <= -900 = go (si + 1) sj n r g b
          | otherwise =
              let li = lightAt i j z
                  c = cols ! (j * ww + i)
                  f ch = trunc (i2f (ch c) * fst li + snd li)
               in go (si + 1) sj (n + 1) (r + f cr) (g + f cg) (b + f cb)
          where
            !i = x * ss + si
            !j = y * ss + sj
            -- only looked at once i and j are known to be inside
            z = zs ! (j * ww + i)
    lightAt i j z = (li, sp)
      where
        !zl = if i > 0 then zs ! (j * ww + i - 1) else z
        !zu = if j > 0 then zs ! ((j - 1) * ww + i) else z
        !zr = if i + 1 < ww then zs ! (j * ww + i + 1) else z
        !zd = if j + 1 < hh then zs ! ((j + 1) * ww + i) else z
        !dx = min (max ((zr - zl) * 1.5) (-3)) 3
        !dy = min (max ((zd - zu) * 1.5) (-3)) 3
        !len = sqrt (dx * dx + dy * dy + 1)
        -- light direction (-0.5, -0.6, 0.62)
        !l = (dx * 0.5 + dy * 0.6 + 0.62) / len
        !li = 0.34 + max l 0 * 0.86
        !sp = max (l - 0.86) 0 * 520

outline :: Sprite -> Sprite
outline s = spriteFrom (sprW s) (sprH s) $ \x y ->
  let p = at s x y
      near = at s (x - 1) y /= 0 || at s (x + 1) y /= 0 || at s x (y - 1) /= 0 || at s x (y + 1) /= 0
   in if p /= 0 then Just p else if near then Just 0x0c0e12 else Nothing
