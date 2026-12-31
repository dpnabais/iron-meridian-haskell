-- | Building the battlefield for each kind of sector.
module Iron.Rules.Tac.Terrain (buildTac) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Word
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Rules.Grid
import Iron.Rules.Tac.State
import Iron.Rules.Types

putObj :: Int -> Int -> Object -> Battle ()
putObj x y o = when (onMap x y) $ modify' $ \t -> t {tObj = setAt (cell x y) o (tObj t), tObjHp = setAt (cell x y) (tough o) (tObjHp t)}

setGround :: Int -> Int -> Terrain -> Battle ()
setGround x y g = modify' $ \t -> t {tGround = setAt (cell x y) g (tGround t)}

house :: Int -> Int -> Int -> Int -> Terrain -> Battle ()
house x y w h floorKind = do
  -- dry land and a clear path all round
  forM_ [y - 1 .. y + h] $ \j -> forM_ [x - 1 .. x + w] $ \i -> when (onMap i j) $ do
    t <- get
    when (gridAt (tGround t) (cell i j) == Water) $ setGround i j Dirt
    when (solid (gridAt (tObj t) (cell i j))) $ putObj i j Empty
  forM_ [y .. y + h - 1] $ \j -> forM_ [x .. x + w - 1] $ \i -> when (onMap i j) $ do
    let sideX = i == x || i == x + w - 1
        sideY = j == y || j == y + h - 1
    setGround i j floorKind
    o <-
      if sideX || sideY
        then
          if sideX && sideY
            then pure Wall
            else (\w' -> if w' then Window else Wall) <$> chance' 28
        else (\b -> if b then Crate else Empty) <$> chance' 10
    putObj i j o
  let mx = x + w `quot` 2
      my = y + h `quot` 2
  putObj mx (y + h - 1) Door
  putObj (x + w - 1) my Door
  back <- chance' 60
  when back $ putObj mx y Door
  side <- chance' 60
  when side $ putObj x my Door
  -- doorways stay clear on both sides
  putObj mx (y + h - 2) Empty
  putObj (x + w - 2) my Empty
  putObj mx (y + 1) Empty
  putObj (x + 1) my Empty

-- | Builds terrain for a kind of sector; the same seed always gives the same place.
buildTac :: SectorKind -> Word32 -> Battle ()
buildTac kind seed = do
  modify' $ \t -> t {tRng = newRng seed}
  forM_ tiles $ \(x, y) -> do
    let q = noise (i2f x / 5) (i2f y / 5) 0 seed
        g
          | kind `elem` [Jungle, Beachhead, Farmland] && q < 0.17 = Water
          | q > 0.66 = Dirt
          | kind == Desert || kind == Mine = Sand
          | otherwise = Grass
    setGround x y g
    putObj x y Empty
    when (g /= Water) $ do
      roll <- below' 100
      let o
            | roll < trees = Tree
            | roll < trees + rocks = Rock
            | roll < trees + rocks + bushes = Bush
            | roll == 99 = Crate
            | otherwise = Empty
      when (o /= Empty) $ putObj x y o
  when (kind `elem` [Airfield, Town, Capital]) $
    -- a road or runway across the middle
    forM_ [0 .. mapN - 1] $ \y -> forM_ [11 .. 14] $ \x -> setGround x y Road >> putObj x y Empty
  case kind of
    Town -> forM_ [(2, 3), (17, 3), (4, 10), (19, 10), (3, 18), (17, 18)] $ \(x, y) -> house x y 6 6 Floor
    Capital -> do
      house 6 6 14 12 Floor
      forM_ [9 .. 14] $ \y -> putObj 10 y (if y == 11 || y == 12 then Door else Wall)
      forM_ [9 .. 14] $ \y -> putObj 15 y (if y == 12 || y == 13 then Door else Wall)
      forM_ [3 .. 22] $ \x -> when (x `rem` 5 /= 0) $ putObj x 3 Sandbags >> putObj x 21 Sandbags
    Airfield -> do
      house 3 4 7 7 Metal
      house 17 13 7 8 Metal
      forM_ [0 .. 3] $ \k -> putObj (17 + k) 7 Barrel
    MissileSite -> do
      house 10 10 7 6 Metal
      forM_ [0 .. 11] $ \k -> when (k `rem` 4 /= 1) $ do
        putObj (7 + k) 7 Sandbags
        putObj (7 + k) 18 Sandbags
        putObj 6 (8 + k * 9 `quot` 12) Sandbags
        putObj 20 (8 + k * 9 `quot` 12) Sandbags
      forM_ [0 .. 2] $ \k -> putObj 18 (9 + k * 2) Barrel
    Mine -> do
      house 4 14 7 6 Metal
      house 15 5 6 6 Floor
      forM_ [0 .. 4] $ \k -> putObj (13 + k) 16 (if even k then Crate else Barrel)
    Jungle -> house 10 10 5 5 Floor
    _
      | kind == Farmland || kind == Beachhead -> house 4 5 6 6 Floor >> house 15 14 7 6 Floor
      | otherwise -> house 9 9 6 5 Floor
  replicateM_ 7 $ do
    x <- (4 +) <$> below' 16
    y <- (4 +) <$> below' 17
    forM_ [x .. x + 2] $ \i -> do
      t <- get
      let g = gridAt (tGround t) (cell i y)
      when (gridAt (tObj t) (cell i y) == Empty && g /= Floor && g /= Water) $ putObj i y Sandbags
  where
    pick def xs = maybe def id (lookup kind xs) :: Int
    trees = pick 3 [(Jungle, 15), (Farmland, 5), (Beachhead, 5), (Town, 4), (Desert, 1), (Mine, 1)]
    rocks = pick 1 [(Desert, 6), (Mine, 7)]
    bushes = pick 4 [(Jungle, 9), (Desert, 2), (Mine, 1)]
