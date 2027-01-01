-- | Shapes, text and buttons. Everything here is a 'Paint' action, which can draw and do nothing else.
module Iron.Draw.Canvas
  ( Paint, Canvas, clip, screenW, screenH, plot, dot, dotMix, dotAdd, rect, rectMix
  , frame, line, lineAdd, disc, discMix, glow, ring
  , panel, bar, text, textC, textR, bigC, wrapText, splitLines, button, tab
  ) where

import Control.Monad
import Data.Bits
import Data.Char (ord)
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Draw.Font
import Iron.Draw.Pixels
import Iron.Rules.Input

frame :: Canvas -> Int -> Int -> Int -> Int -> Color -> Paint ()
frame c x y w h col = do
  rect c x y w 1 col
  rect c x (y + h - 1) w 1 col
  rect c x y 1 h col
  rect c (x + w - 1) y 1 h col

line :: Canvas -> Int -> Int -> Int -> Int -> Color -> Paint ()
line c xa ya xb yb col
  | n == 0 = dot c xa ya col
  | n > 4000 = pure ()
  | otherwise = upto 0 n $ \i -> dot c (xa + (xb - xa) * i `quot` n) (ya + (yb - ya) * i `quot` n) col
  where
    n = max (abs (xb - xa)) (abs (yb - ya))

lineAdd :: Canvas -> Int -> Int -> Int -> Int -> Color -> Paint ()
lineAdd c xa ya xb yb col
  | n == 0 || n > 4000 = pure ()
  | otherwise = upto 0 n $ \i -> dotAdd c (xa + (xb - xa) * i `quot` n) (ya + (yb - ya) * i `quot` n) col
  where
    n = max (abs (xb - xa)) (abs (yb - ya))

-- | Visits every point of a filled ellipse.
ellipse :: Int -> Int -> (Int -> Int -> Paint ()) -> Paint ()
ellipse rx ry f
  | rx < 1 || ry < 1 = pure ()
  | otherwise = upto (-ry) ry $ \j -> upto (-rx) rx $ \i ->
      when (i * i * ry * ry + j * j * rx * rx <= rx * rx * ry * ry) (f i j)
{-# INLINE ellipse #-}

disc :: Canvas -> Int -> Int -> Int -> Int -> Color -> Paint ()
disc c cx cy rx ry col = ellipse rx ry $ \i j -> dot c (cx + i) (cy + j) col

discMix :: Canvas -> Int -> Int -> Int -> Int -> Color -> Int -> Paint ()
discMix c cx cy rx ry col t = ellipse rx ry $ \i j -> dotMix c (cx + i) (cy + j) col t

-- | An additive radial glow.
glow :: Canvas -> Int -> Int -> Int -> Color -> Paint ()
glow c cx cy r col
  | r < 1 || not (touches c cx cy r) = pure ()
  | otherwise = upto (-r) r $ \j -> upto (-r) r $ \i -> do
      let !d = i * i + j * j
      when (d < rr) $ do
        let !t = (rr - d) * 256 `quot` rr
        dotAdd c (cx + i) (cy + j) (shade col (t * t `quot` 256))
  where
    !rr = r * r

ring :: Canvas -> Int -> Int -> Int -> Color -> Paint ()
ring c cx cy r col = range 0 n $ \i -> do
  let a = i2f i * 6.2832 / i2f n
  dot c (cx + roundI (cosf a * i2f r)) (cy + roundI (sinf a * i2f r)) col
  where
    n = r * 7 + 8

-- | A bevelled steel panel.
panel :: Canvas -> Int -> Int -> Int -> Int -> Paint ()
panel c x y w h = do
  range 0 h $ \j -> rect c x (y + j) w 1 (shade 0x1c2630 (256 - j * 60 `quot` max h 1))
  rect c x y w 1 0x53687a
  rect c x y 1 h 0x43566a
  rect c x (y + h - 1) w 1 0x080c10
  rect c (x + w - 1) y 1 h 0x0b1016
  frame c (x + 1) (y + 1) (w - 2) (h - 2) 0x26333f

bar :: Canvas -> Int -> Int -> Int -> Int -> Int -> Int -> Color -> Paint ()
bar c x y w h v m col = do
  rect c x y w h 0x0a0d10
  let n = iclamp v 0 m * (w - 2) `quot` max m 1
  rect c (x + 1) (y + 1) n (h - 2) col
  rect c (x + 1) (y + 1) n 1 (mix col 0xffffff 90)

-- | Glyphs are 5x7 and six pixels apart, with a drop shadow.
text :: Canvas -> Int -> Int -> String -> Color -> Paint ()
text c x0 y s col = zipWithM_ one [x0, x0 + 6 ..] s
  where
    one x ch = glyph c (x + 1) (y + 1) (ord ch) 0x05070a >> glyph c x y (ord ch) col

textC, textR :: Canvas -> Int -> Int -> String -> Color -> Paint ()
textC c x y s = text c (x - length s * 3) y s
textR c x y s = text c (x - length s * 6) y s

glyphDots :: Int -> (Int -> Int -> Paint ()) -> Paint ()
glyphDots ch f = when (ch > 32 && ch < 127) $
  range 0 5 $ \i -> do
    let !bits = fontColumn ch i
    range 0 8 $ \j -> when (testBit bits j) (f i j)
{-# INLINE glyphDots #-}

glyph :: Canvas -> Int -> Int -> Int -> Color -> Paint ()
glyph c x y ch col = glyphDots ch $ \i j -> dot c (x + i) (y + j) col

-- | Large text, k times the size, with a vertical metal gradient.
big :: Canvas -> Int -> Int -> String -> Int -> Color -> Color -> Paint ()
big c x y s k top bot = forM_ (zip [0 ..] s) $ \(n, ch) -> do
  let ox = x + n * 6 * k
  glyphDots (ord ch) $ \i j -> do
    rect c (ox + i * k + k `quot` 2) (y + j * k + k `quot` 2) k k 0x020406
    range 0 k $ \r -> rect c (ox + i * k) (y + j * k + r) k 1 (mix top bot ((j * k + r) * 256 `quot` (7 * k)))

bigC :: Canvas -> Int -> Int -> String -> Int -> Color -> Color -> Paint ()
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
wrapText :: Canvas -> Int -> Int -> Int -> String -> Color -> Paint Int
wrapText c x y w s col = do
  let ls = splitLines (w `quot` 6) s
  zipWithM_ (\k l -> text c x (y + k * 10) l col) [0 ..] ls
  pure (y + 10 * length ls)

-- Buttons -------------------------------------------------------------------

-- | An immediate-mode push button: draws itself and says whether it was clicked this frame.
button :: Canvas -> Input -> Int -> Int -> Int -> Int -> String -> Bool -> Paint Bool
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
tab :: Canvas -> Input -> Int -> Int -> Int -> Int -> String -> Bool -> Paint Bool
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
