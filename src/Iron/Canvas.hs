-- | The 640x360 software framebuffer, its drawing primitives, text and buttons.
module Iron.Canvas
  ( Canvas (..), newCanvas, clip, unclip, screenW, screenH
  , Color, rgb, cr, cg, cb, mix, shade, addc
  , pokePx, dot, dotMix, dotAdd, rect, rectMix, frame, line, lineAdd, disc, discMix, glow, ring
  , panel, bar, text, textC, textR, big, bigC, wrapText, splitLines
  , Input (..), inputFromKeys, down, hit, letter, inside, button, tab
  , kUp, kDown, kLeft, kRight, kSpace, kEnter, kEsc, kTab, kShift, kCtrl, k0, kF11
  , upto, range
  ) where

import Control.Monad
import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed hiding (range)
import Data.Bits
import Data.Char (ord)
import Data.Word
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr
import Foreign.Storable
import Iron.Font
import Iron.Rng

screenW, screenH :: Int
screenW = 640
screenH = 360

-- | 0xRRGGBB.
type Color = Word32

-- | Pixels plus the clip box; drawing outside the box is ignored.
data Canvas = Canvas {cPx :: !(Ptr Word32), cX0, cY0, cX1, cY1 :: !Int}

newCanvas :: IO Canvas
newCanvas = do
  p <- mallocBytes (screenW * screenH * 4)
  fillBytes p 0 (screenW * screenH * 4)
  pure (Canvas p 0 0 screenW screenH)

clip :: Canvas -> Int -> Int -> Int -> Int -> Canvas
clip c x y w h = c {cX0 = max x 0, cY0 = max y 0, cX1 = min (x + w) screenW, cY1 = min (y + h) screenH}

unclip :: Canvas -> Canvas
unclip c = clip c 0 0 screenW screenH

-- | @range a b f@ runs @f@ for a..b-1; @upto a b@ includes b.
range, upto :: Int -> Int -> (Int -> IO ()) -> IO ()
range a b f = go a
  where
    go !i = when (i < b) (f i >> go (i + 1))
{-# INLINE range #-}
upto a b = range a (b + 1)
{-# INLINE upto #-}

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

pokePx :: Canvas -> Int -> Color -> IO ()
pokePx c = pokeElemOff (cPx c)
{-# INLINE pokePx #-}

visible :: Canvas -> Int -> Int -> Bool
visible c x y = x >= cX0 c && x < cX1 c && y >= cY0 c && y < cY1 c
{-# INLINE visible #-}

dot :: Canvas -> Int -> Int -> Color -> IO ()
dot c x y col = when (visible c x y) $ pokeElemOff (cPx c) (y * screenW + x) col
{-# INLINE dot #-}

dotMix :: Canvas -> Int -> Int -> Color -> Int -> IO ()
dotMix c x y col t = when (visible c x y) $ do
  let !i = y * screenW + x
  p <- peekElemOff (cPx c) i
  pokeElemOff (cPx c) i (mix p col t)
{-# INLINE dotMix #-}

dotAdd :: Canvas -> Int -> Int -> Color -> IO ()
dotAdd c x y col = when (visible c x y) $ do
  let !i = y * screenW + x
  p <- peekElemOff (cPx c) i
  pokeElemOff (cPx c) i (addc p col)
{-# INLINE dotAdd #-}

rect :: Canvas -> Int -> Int -> Int -> Int -> Color -> IO ()
rect c x y w h col =
  range (max y (cY0 c)) (min (y + h) (cY1 c)) $ \j ->
    range (max x (cX0 c)) (min (x + w) (cX1 c)) $ \i -> pokeElemOff (cPx c) (j * screenW + i) col

rectMix :: Canvas -> Int -> Int -> Int -> Int -> Color -> Int -> IO ()
rectMix c x y w h col t =
  range (max y (cY0 c)) (min (y + h) (cY1 c)) $ \j ->
    range (max x (cX0 c)) (min (x + w) (cX1 c)) $ \i -> do
      let !k = j * screenW + i
      p <- peekElemOff (cPx c) k
      pokeElemOff (cPx c) k (mix p col t)

frame :: Canvas -> Int -> Int -> Int -> Int -> Color -> IO ()
frame c x y w h col = do
  rect c x y w 1 col
  rect c x (y + h - 1) w 1 col
  rect c x y 1 h col
  rect c (x + w - 1) y 1 h col

line :: Canvas -> Int -> Int -> Int -> Int -> Color -> IO ()
line c xa ya xb yb col
  | n == 0 = dot c xa ya col
  | n > 4000 = pure ()
  | otherwise = upto 0 n $ \i -> dot c (xa + (xb - xa) * i `quot` n) (ya + (yb - ya) * i `quot` n) col
  where
    n = max (abs (xb - xa)) (abs (yb - ya))

lineAdd :: Canvas -> Int -> Int -> Int -> Int -> Color -> IO ()
lineAdd c xa ya xb yb col
  | n == 0 || n > 4000 = pure ()
  | otherwise = upto 0 n $ \i -> dotAdd c (xa + (xb - xa) * i `quot` n) (ya + (yb - ya) * i `quot` n) col
  where
    n = max (abs (xb - xa)) (abs (yb - ya))

-- | Visits every point of a filled ellipse.
ellipse :: Int -> Int -> (Int -> Int -> IO ()) -> IO ()
ellipse rx ry f
  | rx < 1 || ry < 1 = pure ()
  | otherwise = upto (-ry) ry $ \j -> upto (-rx) rx $ \i ->
      when (i * i * ry * ry + j * j * rx * rx <= rx * rx * ry * ry) (f i j)
{-# INLINE ellipse #-}

disc :: Canvas -> Int -> Int -> Int -> Int -> Color -> IO ()
disc c cx cy rx ry col = ellipse rx ry $ \i j -> dot c (cx + i) (cy + j) col

discMix :: Canvas -> Int -> Int -> Int -> Int -> Color -> Int -> IO ()
discMix c cx cy rx ry col t = ellipse rx ry $ \i j -> dotMix c (cx + i) (cy + j) col t

-- | An additive radial glow.
glow :: Canvas -> Int -> Int -> Int -> Color -> IO ()
glow c cx cy r col
  | r < 1 || cx + r < cX0 c || cx - r > cX1 c || cy + r < cY0 c || cy - r > cY1 c = pure ()
  | otherwise = upto (-r) r $ \j -> upto (-r) r $ \i -> do
      let !d = i * i + j * j
      when (d < rr) $ do
        let !t = (rr - d) * 256 `quot` rr
        dotAdd c (cx + i) (cy + j) (shade col (t * t `quot` 256))
  where
    !rr = r * r

ring :: Canvas -> Int -> Int -> Int -> Color -> IO ()
ring c cx cy r col = range 0 n $ \i -> do
  let a = i2f i * 6.2832 / i2f n
  dot c (cx + roundI (cosf a * i2f r)) (cy + roundI (sinf a * i2f r)) col
  where
    n = r * 7 + 8

-- | A bevelled steel panel.
panel :: Canvas -> Int -> Int -> Int -> Int -> IO ()
panel c x y w h = do
  range 0 h $ \j -> rect c x (y + j) w 1 (shade 0x1c2630 (256 - j * 60 `quot` max h 1))
  rect c x y w 1 0x53687a
  rect c x y 1 h 0x43566a
  rect c x (y + h - 1) w 1 0x080c10
  rect c (x + w - 1) y 1 h 0x0b1016
  frame c (x + 1) (y + 1) (w - 2) (h - 2) 0x26333f

bar :: Canvas -> Int -> Int -> Int -> Int -> Int -> Int -> Color -> IO ()
bar c x y w h v m col = do
  rect c x y w h 0x0a0d10
  let n = iclamp v 0 m * (w - 2) `quot` max m 1
  rect c (x + 1) (y + 1) n (h - 2) col
  rect c (x + 1) (y + 1) n 1 (mix col 0xffffff 90)

-- | Glyphs are 5x7 and six pixels apart, with a drop shadow.
text :: Canvas -> Int -> Int -> String -> Color -> IO ()
text c x0 y s col = zipWithM_ one [x0, x0 + 6 ..] s
  where
    one x ch = glyph c (x + 1) (y + 1) (ord ch) 0x05070a >> glyph c x y (ord ch) col

textC, textR :: Canvas -> Int -> Int -> String -> Color -> IO ()
textC c x y s = text c (x - length s * 3) y s
textR c x y s = text c (x - length s * 6) y s

glyphDots :: Int -> (Int -> Int -> IO ()) -> IO ()
glyphDots ch f = when (ch > 32 && ch < 127) $
  range 0 5 $ \i -> do
    let !bits = fontColumn ch i
    range 0 8 $ \j -> when (testBit bits j) (f i j)
{-# INLINE glyphDots #-}

glyph :: Canvas -> Int -> Int -> Int -> Color -> IO ()
glyph c x y ch col = glyphDots ch $ \i j -> dot c (x + i) (y + j) col

-- | Large text, k times the size, with a vertical metal gradient.
big :: Canvas -> Int -> Int -> String -> Int -> Color -> Color -> IO ()
big c x y s k top bot = forM_ (zip [0 ..] s) $ \(n, ch) -> do
  let ox = x + n * 6 * k
  glyphDots (ord ch) $ \i j -> do
    rect c (ox + i * k + k `quot` 2) (y + j * k + k `quot` 2) k k 0x020406
    range 0 k $ \r -> rect c (ox + i * k) (y + j * k + r) k 1 (mix top bot ((j * k + r) * 256 `quot` (7 * k)))

bigC :: Canvas -> Int -> Int -> String -> Int -> Color -> Color -> IO ()
bigC c x y s k = big c (x - length s * 3 * k) y s k

-- | Breaks text into lines of at most the given number of characters.
splitLines :: Int -> String -> [String]
splitLines cols = go "" . words
  where
    go cur [] = [cur]
    go "" (w : ws) = go w ws
    go cur (w : ws)
      | length cur + length w + 1 > cols = cur : go w ws
      | otherwise = go (cur ++ " " ++ w) ws

-- | Word-wrapped text; returns the y after the last line.
wrapText :: Canvas -> Int -> Int -> Int -> String -> Color -> IO Int
wrapText c x y w s col = do
  let ls = splitLines (w `quot` 6) s
  zipWithM_ (\k l -> text c x (y + k * 10) l col) [0 ..] ls
  pure (y + 10 * length ls)

-- Input ---------------------------------------------------------------------

-- | One frame of input. A key has bit 0 while held and bit 1 on the frame it went down.
data Input = Input
  { iKeys :: !(UArray Int Int)
  , iMx, iMy :: !Int
  , iClick, iRclick, iHeld :: !Bool
  , iWheel :: !Int
  }

-- | Slots 0..55 are keys, 56 and 57 mouse buttons, 60..62 pointer position and wheel.
inputFromKeys :: UArray Int Int -> Input
inputFromKeys k =
  Input k (k ! 60) (k ! 61) (testBit (k ! 56) 1) (testBit (k ! 57) 1) (testBit (k ! 56) 0) (k ! 62)

down, hit :: Input -> Int -> Bool
down i k = testBit (unsafeAt (iKeys i) k) 0
hit i k = testBit (unsafeAt (iKeys i) k) 1

kUp, kDown, kLeft, kRight, kSpace, kEnter, kEsc, kTab, kShift, kCtrl, k0, kF11 :: Int
kUp = 0
kDown = 1
kLeft = 2
kRight = 3
kSpace = 4
kEnter = 5
kEsc = 6
kTab = 7
kShift = 8
kCtrl = 9
k0 = 10
kF11 = 47

-- | The key code of a letter key.
letter :: Char -> Int
letter ch = 20 + ord ch - ord 'A'

inside :: Input -> Int -> Int -> Int -> Int -> Bool
inside i x y w h = iMx i >= x && iMx i < x + w && iMy i >= y && iMy i < y + h

-- | An immediate-mode push button: draws itself and says whether it was clicked this frame.
button :: Canvas -> Input -> Int -> Int -> Int -> Int -> String -> Bool -> IO Bool
button c i x y w h label on = do
  let hot = on && inside i x y w h
      base
        | not on = 0x1a1f24
        | hot = 0x5a6a34
        | otherwise = 0x33421f
  range 0 h $ \j -> rect c x (y + j) w 1 (shade base (300 - j * 120 `quot` h))
  frame c x y w h 0x080a08
  rect c (x + 1) (y + 1) (w - 2) 1 (shade base 420)
  textC c (x + w `quot` 2) (y + h `quot` 2 - 3) label (if not on then 0x59636b else if hot then 0xfff3b0 else 0xd7e0a8)
  pure (hot && iClick i)

-- | A toggle-style tab.
tab :: Canvas -> Input -> Int -> Int -> Int -> Int -> String -> Bool -> IO Bool
tab c i x y w h label sel = do
  let hot = inside i x y w h
      base
        | sel = 0x8a5a18
        | hot = 0x3f5266
        | otherwise = 0x243240
  range 0 h $ \j -> rect c x (y + j) w 1 (shade base (300 - j * 120 `quot` h))
  frame c x y w h 0x080a08
  textC c (x + w `quot` 2) (y + h `quot` 2 - 3) label (if sel then 0xffe9b8 else 0xb8c8d6)
  pure (hot && iClick i)
