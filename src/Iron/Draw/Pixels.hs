{-# LANGUAGE DerivingStrategies #-}

-- | The picture in memory. This is the only module under @Draw@ that handles raw memory.
--
-- 'Paint' is 'IO' with everything taken away except writing pixels, and its constructor is not
-- exported. Code of type @Paint a@ therefore cannot open a file, play a sound or call the system.
-- Every write in this module is checked against the clip box, which never reaches outside the
-- picture ('clip' cuts it to size), so no drawing code can write past the end of the buffer.
--
-- Drawing code imports "Iron.Draw.Canvas" instead, which leaves out the last three names below.
module Iron.Draw.Pixels
  ( Paint, Canvas, clip, screenW, screenH, plot, dot, dotMix, dotAdd, rect, rectMix, touches
  , -- * For the main loop only
    newCanvas, runPaint, pixels
  ) where

import Control.Monad
import Data.Word
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr
import Foreign.Storable
import Iron.Base.Color
import Iron.Base.Maths

-- | An action that can only draw.
newtype Paint a = Paint (IO a) deriving newtype (Functor, Applicative, Monad)

-- | Performs the drawing.
runPaint :: Paint a -> IO a
runPaint (Paint io) = io

screenW, screenH :: Int
screenW = 640
screenH = 360

-- | Pixels plus the clip box; drawing outside the box is ignored.
data Canvas = Canvas {cPx :: !(Ptr Word32), cX0, cY0, cX1, cY1 :: !Int}

newCanvas :: IO Canvas
newCanvas = do
  p <- mallocBytes (screenW * screenH * 4)
  fillBytes p 0 (screenW * screenH * 4)
  pure (Canvas p 0 0 screenW screenH)

-- | Where the finished frame is, for handing it to the window.
pixels :: Canvas -> Ptr Word32
pixels = cPx

-- | The same picture with a clip box of the given corner and size.
clip :: Canvas -> Int -> Int -> Int -> Int -> Canvas
clip c x y w h = c {cX0 = max x 0, cY0 = max y 0, cX1 = min (x + w) screenW, cY1 = min (y + h) screenH}

-- | Whether a box around a point overlaps the clip box: centre and reach.
touches :: Canvas -> Int -> Int -> Int -> Bool
touches c x y r = not (x + r < cX0 c || x - r > cX1 c || y + r < cY0 c || y - r > cY1 c)

visible :: Canvas -> Int -> Int -> Bool
visible c x y = x >= cX0 c && x < cX1 c && y >= cY0 c && y < cY1 c
{-# INLINE visible #-}

-- | Fills the whole clip box from a function of the position.
plot :: Canvas -> (Int -> Int -> Color) -> Paint ()
plot c f = Paint $
  range (cY0 c) (cY1 c) $ \y -> do
    let !row = f y
    range (cX0 c) (cX1 c) $ \x -> pokeElemOff (cPx c) (y * screenW + x) (row x)
{-# INLINE plot #-}

dot :: Canvas -> Int -> Int -> Color -> Paint ()
dot c x y col = Paint $ when (visible c x y) $ pokeElemOff (cPx c) (y * screenW + x) col
{-# INLINE dot #-}

-- | Changes one pixel, if it is inside the clip box.
adjust :: Canvas -> Int -> Int -> (Color -> Color) -> Paint ()
adjust c x y f = Paint $ when (visible c x y) $ do
  let !i = y * screenW + x
  p <- peekElemOff (cPx c) i
  pokeElemOff (cPx c) i (f p)
{-# INLINE adjust #-}

-- | Blends a pixel toward a colour by t/256.
dotMix :: Canvas -> Int -> Int -> Color -> Int -> Paint ()
dotMix c x y col t = adjust c x y (\p -> mix p col t)
{-# INLINE dotMix #-}

-- | Adds light to a pixel.
dotAdd :: Canvas -> Int -> Int -> Color -> Paint ()
dotAdd c x y col = adjust c x y (`addc` col)
{-# INLINE dotAdd #-}

rect :: Canvas -> Int -> Int -> Int -> Int -> Color -> Paint ()
rect c x y w h col = plot (within c x y w h) (\_ _ -> col)

rectMix :: Canvas -> Int -> Int -> Int -> Int -> Color -> Int -> Paint ()
rectMix c x y w h col t =
  range (cY0 b) (cY1 b) $ \j -> range (cX0 b) (cX1 b) $ \i -> dotMix b i j col t
  where
    b = within c x y w h

-- | The part of the clip box inside a rectangle.
within :: Canvas -> Int -> Int -> Int -> Int -> Canvas
within c x y w h = c {cX0 = max x (cX0 c), cY0 = max y (cY0 c), cX1 = min (x + w) (cX1 c), cY1 = min (y + h) (cY1 c)}
