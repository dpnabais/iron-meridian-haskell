-- | Colours and how to mix them. Only arithmetic; nothing here can touch the screen.
module Iron.Base.Color (Color, rgb, cr, cg, cb, mix, shade, addc) where

import Data.Bits
import Data.Word
import Iron.Base.Maths

-- | 0xRRGGBB.
type Color = Word32

rgb :: Int -> Int -> Int -> Color
rgb r g b = (chan r `unsafeShiftL` 16) .|. (chan g `unsafeShiftL` 8) .|. chan b
  where
    chan v = fromIntegral (iclamp v 0 255)
{-# INLINE rgb #-}

cr, cg, cb :: Color -> Int
cr c = fromIntegral ((c `unsafeShiftR` 16) .&. 255)
cg c = fromIntegral ((c `unsafeShiftR` 8) .&. 255)
cb c = fromIntegral (c .&. 255)
{-# INLINE cr #-}
{-# INLINE cg #-}
{-# INLINE cb #-}

-- | Blends the first colour toward the second by t/256.
mix :: Color -> Color -> Int -> Color
mix a b t = (rb + rb2) .|. (g + g2)
  where
    !k = fromIntegral (iclamp t 0 256) :: Word32
    !j = 256 - k
    !rb = (((a .&. 0xff00ff) * j) `unsafeShiftR` 8) .&. 0xff00ff
    !rb2 = (((b .&. 0xff00ff) * k) `unsafeShiftR` 8) .&. 0xff00ff
    !g = (((a .&. 0xff00) * j) `unsafeShiftR` 8) .&. 0xff00
    !g2 = (((b .&. 0xff00) * k) `unsafeShiftR` 8) .&. 0xff00

-- | Scales brightness by t/256; above 256 brightens.
shade :: Color -> Int -> Color
shade a t = rgb (cr a * t `quot` 256) (cg a * t `quot` 256) (cb a * t `quot` 256)

addc :: Color -> Color -> Color
addc a b = rgb (cr a + cr b) (cg a + cg b) (cb a + cb b)
