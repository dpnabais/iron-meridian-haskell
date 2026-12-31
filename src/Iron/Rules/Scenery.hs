-- | The ground a flight passes over: pure picture data, worked out once when the mission starts.
module Iron.Rules.Scenery (fieldW, bgH, paintGround) where

import Control.Monad
import Data.Array.Base
import Data.Array.ST (runSTUArray)
import Data.Bits
import Data.Word
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Rules.Types

-- | Playfield width; the rest of the screen is the cockpit panel.
fieldW :: Int
fieldW = 448

-- | Height of the scrolling ground before it repeats.
bgH :: Int
bgH = 720

-- | The scrolling ground for a kind of sector, and the cloud density above it.
paintGround :: SectorKind -> Word32 -> (UArray Int Word32, UArray Int Word8)
paintGround kind seed = (ground, clouds)
  where
    size = fieldW * bgH
    dry = kind == Desert || kind == Mine
    sea
      | kind `elem` [Beachhead, Town, Farmland] = 0.44
      | dry = 0.22
      | otherwise = 0.38 :: Float
    lo
      | dry = 0xc09c60
      | kind == Jungle = 0x2c5228
      | otherwise = 0x567038
    hi
      | dry = 0x84603c
      | kind == Jungle = 0x4a7a34
      | otherwise = 0x7c7458
    each :: (Int -> Int -> a) -> [a]
    each f = [f x y | y <- [0 .. bgH - 1], x <- [0 .. fieldW - 1]]
    hs :: UArray Int Float
    hs = listArray (0, size - 1) (each (\x y -> fbm (i2f x / 90) (i2f y / 90) 8 seed))
    clouds = listArray (0, size - 1) (each cloudAt)
    cloudAt x y
      | w > 0.56 = fromIntegral (min (trunc ((w - 0.56) * 900)) 110)
      | otherwise = 0
      where
        w = fbm (i2f x / 120 + 50) (i2f y / 120) 6 (seed + 9)
    land x y
      | q < sea = if q > sea - 0.008 then 0xa8d0c8 else mix 0x2f7488 0x0e2c44 (trunc ((sea - q) * 900))
      | otherwise = shade base (iclamp li 110 360)
      where
        q = unsafeAt hs (y * fieldW + x)
        up = unsafeAt hs (((y + bgH - 2) `rem` bgH) * fieldW + max (x - 2) 0)
        li = 226 + trunc ((q - up) * 3200) + fromIntegral (hash2 x y 4 .&. 23)
        base = if q < sea + 0.02 then 0xc8b47c else mix lo hi (trunc ((q - sea) * 900))
    ground = runSTUArray $ do
      g <- newListArray (0, size - 1) (each (\x y -> shade (land x y) 215))
      -- roofs near settled land
      when (kind `elem` [Town, Capital, Airfield, MissileSite, Mine]) $ forM_ [0 .. 45] $ \n -> do
        let h k m = fromIntegral (hash2 n k seed `rem` m) :: Int
            bx = h 1 420
            by = h 2 690
            bw = 10 + h 3 16
            bh = 10 + h 4 14
            roof = [0x8a4a38, 0x7c7a70, 0x9a8a68] !! h 5 3
            cells = [(i, j) | j <- [0 .. bh - 1], i <- [0 .. bw - 1]]
        when (unsafeAt hs (by * fieldW + bx) > sea + 0.03) $ do
          forM_ cells $ \(i, j) -> do
            let k = ((by + j + 4) `rem` bgH) * fieldW + min (bx + i + 4) (fieldW - 1)
            p <- readArray g k
            writeArray g k (shade p 130)
          forM_ cells $ \(i, j) -> do
            let t
                  | i == 0 || j == 0 = 330
                  | j < bh `quot` 2 = 250
                  | otherwise = 180
            writeArray g (((by + j) `rem` bgH) * fieldW + min (bx + i) (fieldW - 1)) (shade roof (t * 215 `quot` 256))
      pure g
