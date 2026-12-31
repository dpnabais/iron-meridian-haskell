-- | Every sprite in the game, modelled once at start-up.
module Iron.Draw.Art
  ( Art (..), newArt, ship, groundTile, objSprite, manSprite
  , ShipSprite (..), Pose (..), dirX, dirY
  , oNone, oWall, oWindow, oDoor, oTree, oCrate, oBags, oRock, oBush, oRubble, oBarrel
  , gGrass, gSand, gDirt, gFloor, gWater, gRoad, gMetal
  , sectW, sectH
  ) where

import Data.Array
import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed (UArray)
import qualified Data.Array.Unboxed as U
import Data.Bits
import Data.Word
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Draw.Model
import Iron.Rules.Data

data ShipSprite
  = SPlayer | SBank | SDrone | SFighter | SBomber | SDart | SGunship | STurret
  | SBoss | SFort | SRocket | SCash | SPower | SRepair | SPod
  deriving (Eq, Enum, Bounded, Show)

data Pose = Stand | WalkA | WalkB | Crouch | Dead deriving (Eq, Enum, Bounded)

-- Objects standing on a tactical tile.
oNone, oWall, oWindow, oDoor, oTree, oCrate, oBags, oRock, oBush, oRubble, oBarrel :: Int
oNone = 0
oWall = 1
oWindow = 2
oDoor = 3
oTree = 4
oCrate = 5
oBags = 6
oRock = 7
oBush = 8
oRubble = 9
oBarrel = 10

-- Kinds of ground.
gGrass, gSand, gDirt, gFloor, gWater, gRoad, gMetal :: Int
gGrass = 0
gSand = 1
gDirt = 2
gFloor = 3
gWater = 4
gRoad = 5
gMetal = 6

data Art = Art
  { artShips :: !(Array Int Sprite)
  , artGround :: !(Array Int Sprite)
  , artObjs :: !(Array Int Sprite)
  , artMen :: !(Array Int Sprite)
  , artMap :: !Sprite
  }

ship :: Art -> ShipSprite -> Sprite
ship a k = artShips a ! fromEnum k

-- | One of four variants of a ground tile.
groundTile :: Art -> Int -> Int -> Sprite
groundTile a k variant = artGround a ! (k * 4 + variant)

objSprite :: Art -> Int -> Sprite
objSprite a o = artObjs a ! o

-- | Team (0 mercs, 1 regime, 2 militia, 3 palace guard), pose and facing 0..7.
manSprite :: Art -> Int -> Pose -> Int -> Sprite
manSprite a team pose d = artMen a ! (team * 40 + fromEnum pose * 8 + d)

-- | Steps for the eight facings.
dirX, dirY :: UArray Int Int
dirX = utable [1, 1, 0, -1, -1, -1, 0, 1]
dirY = utable [0, 1, 1, 1, 0, -1, -1, -1]

-- | Models everything; the result is fully evaluated.
newArt :: Art
newArt = force' $ Art (table ships) (table ground) (table objs) (table men) paintMap
  where
    men = [man t p d | t <- [0 .. 3], p <- [minBound ..], d <- [0 .. 7]]
    force' a = foldr seq (artMap a `seq` a) (concatMap elems [artShips a, artGround a, artObjs a, artMen a])

-- The air ---------------------------------------------------------------------

playerShip :: Float -> Sprite
playerShip k =
  model 34 36 True $
    wing (10 * k) (-2) 9 (2 * k) (6.5 * k) (1.5 * k) 0 2 2 steel
      <> wing (13.5 * k) (-5) 7 1.2 1.6 0 1 2 1.2 0x59636f
      <> wing (6 * k) 3 13 (2.4 * k) (3 * k) 0 2 3 1.6 blue
      <> slab 0 (-15) 10 0.8 (4.6 * k) 0 2 4.5 3 steel
      <> slab 0 4 14 (3 * k) (2.2 * k) 0 5 2 1.5 0x5d6f82
      <> ell 0 (-4) (2 * k) 4.4 6 3 0x35d0e8
      <> wing (4.5 * k) 9 16 1 1.6 1 3 3 1 blue
      <> pair (6 * k) 13.5 1.8 1.5 4 1 0x2a2f36
  where
    steel = 0x8fa3b8
    blue = 0x3a6fb0

-- | In the order of 'ShipSprite'.
ships :: [Sprite]
ships =
  [ playerShip 1
  , playerShip 0.72
  , -- drone
    model 20 20 True $
      ell 0 0 8.5 8.5 0 3 0x8a4038
        <> ell 0 0 5 5 2 3 0x4a4f58
        <> ell 0 1 2.2 2.2 5 2 0xffa030
        <> pair 8 2 1.4 4 1 1.5 0x5a5f68
  , -- fighter
    model 28 28 True $
      wing 8 (-6) 5 5 1.4 2 0 2 1.6 0x6d7a3a
        <> slab 0 (-12) 11 3.4 0.9 0 1 4 2.4 0x8f9a55
        <> ell 0 3 1.6 3.4 4 2.5 0xffc860
        <> wing 3.6 (-12) (-5) 1.8 1.2 0 2 2.5 1 0x505a30
        <> wing 9.5 (-2) 7 0.8 0.8 0 2 1.5 0.8 0x33383c
  , -- bomber
    model 48 38 True $
      wing 12 (-8) 5 11 6 (-2) 0 2.4 2.2 0x6a5d4c
        <> slab 0 (-16) 16 4.6 3 0 2 5 3 0x8a7a62
        <> pair 9 2 2.6 6 2 3 0x57504a
        <> pair 17 0 2.2 5 2 3 0x57504a
        <> pair 9 7 1.4 1.2 4 1 0xff7030
        <> pair 17 4.5 1.2 1.1 4 1 0xff7030
        <> ell 0 10 2.2 3.6 5 3 0x70c0d0
        <> wing 5.5 (-17) (-12) 5 3 0 3 2 1.2 0x5e5342
  , -- dart
    model 16 24 True $
      slab 0 (-10) 11 2.8 0.4 0 1 4 2 0xb03028
        <> wing 4 (-10) 1 3 0.6 (-1.5) 0 2 1.2 0x60282a
        <> ell 0 (-8) 1.8 2 4 2 0xffe080
  , -- gunship
    model 40 40 True $
      wing 12 (-9) 9 4 5.5 0 0 3 2 0x4b5b6b
        <> slab 0 (-17) 17 6 3.6 0 1 5 3 0x64788c
        <> pair 12 0 4.6 4.6 3 2 0x22282e
        <> pair 12 0 1.4 1.4 5 1.6 0xa0b0c0
        <> ell 0 7 2.8 4.6 5 3 0xe06048
        <> wing 5 8 18 0.9 0.9 0 4 2 0.9 0x2d3238
  , -- turret
    model 28 28 True $
      slab 0 (-12) 12 11 11 0 0 2 3 0x6f6a58
        <> ell 0 0 9 9 1 3 0x4d5440
        <> ell 0 0 5.6 5.6 3 4 0x7c8660
  , -- airship boss
    model 150 86 True $
      wing 44 (-20) 18 26 14 (-6) 0 5 4 0x4e5866
        <> wing 30 (-34) 28 8 11 0 3 6 4 0x6a7686
        <> slab 0 (-38) 36 18 9 0 5 9 6 0x8b96a4
        <> slab 0 (-24) 14 9 6 0 12 5 3 0x9c3a30
        <> ell 0 22 5 8 12 5 0xffb040
        <> pair 30 14 6.5 6.5 9 3 0x2c3138
        <> pair 30 14 3 3 12 3 0xff5030
        <> pair 58 2 7 7 4 4 0x2c3138
        <> pair 58 2 3 3 8 3 0xffc040
        <> wing 14 20 40 1.8 1.8 0 9 3 1.4 0x23282e
        <> pair 30 (-30) 5 4 8 2 0x40a0ff
  , -- fortress boss
    model 170 100 True $
      slab 0 (-46) 40 78 62 0 0 5 6 0x57503f
        <> wing 52 (-34) 26 20 17 0 4 5 4 0x777056
        <> slab 0 (-40) 32 28 22 0 4 8 5 0x8a8468
        <> slab 0 (-28) 6 16 14 0 11 5 3 0xa02c28
        <> ell 0 18 8 8 11 6 0xffb840
        <> pair 52 6 11 11 8 3 0x33362e
        <> pair 52 6 5.5 5.5 10 5 0xff5838
        <> pair 52 (-24) 8 5 8 2 0x2d302a
        <> wing 26 20 47 2.4 2.4 0 10 3 1.6 0x23261f
        <> pair 12 (-36) 3 2 14 2 0xffe070
  , -- rocket, pointing up
    model 8 16 True $
      slab 0 (-7) 5 0.6 1.9 0 1 2.5 1.2 0xc8d0d8
        <> wing 2 2 7 0.6 1.5 0.4 0 1 0.8 0xc03828
  , -- pickups
    model 18 18 True $
      ell 0 0 7.5 7.5 0 3 0xc89020
        <> ell 0 0 5.2 5.2 2.5 1 0xffd860
  , model 18 18 True $
      slab 0 (-8) 8 7.5 7.5 0 0 3 2.4 0x9030a0
        <> ell 0 0 4.4 4.4 2 3 0xff80ff
  , model 18 18 True $
      slab 0 (-8) 8 7.5 7.5 0 0 3 2.4 0xd0d4d8
        <> slab 0 (-5) 5 1.6 1.6 0 3 2 0.8 0xd02828
        <> slab 0 (-1.6) 1.6 5 5 0 3 2 0.8 0xd02828
  , -- side pod
    model 12 20 True $
      slab 0 (-8) 7 1.4 3.6 0 0 4 1.8 0x7f93a8
        <> ell 0 1 1.4 3 4 1.4 0xffa040
  ]

-- The ground ------------------------------------------------------------------

-- | Whether a pixel lies in the 32x16 tile diamond.
inDiamond :: Int -> Int -> Bool
inDiamond x y = abs (2 * x - 31) + abs (2 * y - 15) * 2 <= 32

ground :: [Sprite]
ground = [spriteFrom 32 16 (tile k n) | k <- [0 .. 6], n <- [0 .. 3]]
  where
    base k = [0x4c6a30, 0xb89a62, 0x7a5c3c, 0x8a7864, 0x24506e, 0x5c5c58, 0x4e565c] !! k
    tile k n x y
      | not (inDiamond x y) = Nothing
      | k == gGrass && grain > 28 = Just (shade 0x7a9a48 256)
      | otherwise = Just (shade (base k) light)
      where
        q = noise (i2f x * 0.28 + 40 * i2f n) (i2f y * 0.5) 0 (fromIntegral (k * 7 + 3))
        grain = fromIntegral (hash2 (x + n * 50) y (fromIntegral k) .&. 31) :: Int
        u = x + 2 * y
        w = 2 * y - x + 64
        light
          | k == gFloor = if u `rem` 16 == 0 || w `rem` 16 == 0 then 170 else 236 + grain `quot` 2
          | k == gMetal = if u `rem` 32 < 2 || w `rem` 32 < 2 then 150 else 240 + grain `quot` 3
          | k == gWater = 210 + trunc (q * 110)
          | otherwise = 200 + trunc (q * 70) + grain

-- | An isometric block of height h with a brick-like texture. The tile diamond is at its bottom.
block :: Int -> Color -> Color -> Int -> Int -> Sprite
block h top side brick inset = paintSprite (concat [column x y | y <- [0 .. 15], x <- [0 .. 31]]) (emptySprite 32 (16 + h))
  where
    lim = 32 - inset * 2
    bits' v m = fromIntegral (v .&. m) :: Int
    column x y
      | dx + abs (2 * y - 15) * 2 > lim = []
      | otherwise = (x, y, shade top (235 + bits' (hash2 x y 5) 31)) : if low then map face [1 .. h] else []
      where
        dx = abs (2 * x - 31)
        low = dx + abs (2 * (y + 1) - 15) * 2 > lim && y >= 7
        left = x < 16
        run = if left then x else 31 - x
        face d = (x, y + d, shade side (t2 * (300 - d * 60 `quot` h) `quot` 256))
          where
            t0 = if left then 200 else 132 :: Int
            mortar = brick > 0 && (d `rem` brick == 0 || (run + (d `quot` brick) `rem` 2 * 4) `rem` 8 == 0)
            t1 = if mortar then t0 * 3 `quot` 4 else t0
            t2 = t1 + bits' (hash2 x d 9) 15

-- | Paints a rectangle on both visible faces of a block; the run is 0 at the outer corner.
panelOn :: Int -> Int -> Int -> Int -> Int -> Color -> Sprite -> Sprite
panelOn xa xb lo hi h col =
  paintSprite
    [ (x, 8 + run `quot` 2 + h - d, shade col (if left then 256 else 170))
    | x <- [0 .. 31]
    , let left = x < 16
          run = if left then x else 31 - x
    , run >= xa && run < xb
    , d <- [lo .. hi - 1]
    ]

-- | In the order of the object constants.
objs :: [Sprite]
objs =
  [ emptySprite 1 1
  , block 24 0xc0ac8c 0xb49a78 6 0
  , panelOn 4 13 8 9 24 0x6a5438 . panelOn 8 9 9 19 24 0x6a5438 . panelOn 4 13 9 19 24 0x5a8aa0 $ block 24 0xc0ac8c 0xb49a78 6 0
  , panelOn 11 13 8 10 24 0xe0c060 . panelOn 3 14 0 20 24 0x5e3c20 $ block 24 0x8c6a42 0x9a7a50 0 0
  , -- tree
    leafy 21 . model 44 58 True $
      limb (0, 26, 0) (1, 2, 0) 2.2 0x6a4a2c
        <> ell 0 (-2) 15 12 4 9 0x2f5a24
        <> ell (-9) 1 10 8 8 7 0x3a6a2a
        <> ell 9 2 10 8 8 7 0x2c5222
        <> ell (-3) (-11) 11 9 10 7 0x4a7e34
        <> ell 6 (-8) 8 7 12 6 0x3f722e
  , panelOn 4 15 5 7 12 0x5e4220 $ block 12 0xa07c48 0x8c6838 0 3
  , -- sandbags
    model 32 24 True $
      mconcat [ell (i2f k * 6.4 - 9.6 + i2f r * 1.6) (6 - i2f r * 5) 4.2 3.2 (i2f r * 2) 3 0xa89468 | r <- [0, 1], k <- [0 .. 3]]
  , -- rock
    leafy 12 . model 34 34 True $
      ell 0 3 14 11 0 8 0x7c7668 <> ell (-4) (-4) 9 9 4 7 0x8c8676 <> ell 6 6 8 7 4 6 0x6c675a
  , -- bush
    leafy 33 . model 32 24 False $
      ell (-6) 3 8 6 0 6 0x4a7030 <> ell 6 4 8 6 1 6 0x42682c <> ell 0 (-2) 9 7 3 6 0x5a8238
  , -- rubble
    model 32 18 True $
      mconcat
        [ ell (h 1 24 - 12) (h 2 9 - 4 + 1) 3 2 0 2.4 (if k `rem` 3 == 0 then 0x8c7a60 else 0x6e6252)
        | k <- [0 .. 11]
        , let h row n = i2f (fromIntegral (hash2 k row 3 `rem` n))
        ]
  , -- fuel barrel
    model 18 26 True $
      slab 0 (-8) 9 6 6 0 0 5 5 0xb03a26 <> ell 0 (-8) 6 3 4 1 0xd05a3a <> slab 0 (-1) 2 6 6 0 0.4 5 5 0xe0c040
  ]

-- | Speckles a sprite like leaves or stone.
leafy :: Word32 -> Sprite -> Sprite
leafy seed s = s {sprPx = U.listArray (0, n - 1) (map speckle [0 .. n - 1])}
  where
    n = sprW s * sprH s
    speckle i = case unsafeAt (sprPx s) i of
      0 -> 0
      p -> shade (p .&. 0xffffff) (190 + fromIntegral (hash2 (i `rem` 61) (i `quot` 61) seed .&. 127)) .|. 0xff000000

man :: Int -> Pose -> Int -> Sprite
man team pose d = model 36 38 True body
  where
    -- uniform, vest, helmet, skin
    (uni, vest, helm, skin) = case team of
      0 -> (0x56703e, 0x3c4a34, 0x4a5a3a, 0xd8a078)
      1 -> (0x7a4a3c, 0x4a2a28, 0x5c2c28, 0xc89070)
      2 -> (0x4c6488, 0x35445c, 0x3c5274, 0xd0a080)
      _ -> (0x33363c, 0x1c1e22, 0x24262a, 0xc89878)
    body = case pose of
      Dead ->
        ell 0 12 11 5 (-4) 1 0x7a1010
          <> limb (-9, 9, 0) (-2, 11, 0) 2.2 uni
          <> limb (-8, 13, 0) (-2, 12, 0) 2.2 uni
          <> ell 2 11 6 3.6 2 3 vest
          <> ell 10 10 3 2.8 2 3 helm
          <> limb (3, 13, 2) (8, 15, 2) 1.4 uni
      Crouch -> crouchedLegs <> upper
      _ -> standingLegs <> upper
    -- forward and sideways on the ground plane, projected to the screen
    gx0 = i2f (dirX U.! d)
    gy0 = i2f (dirY U.! d)
    n = sqrt (gx0 * gx0 + gy0 * gy0)
    gx = gx0 / n
    gy = gy0 / n
    fx = (gx - gy) * 0.9
    fy = (gx + gy) * 0.45
    sx = (0 - gy - gx) * 0.9
    sy = (gx - gy) * 0.45
    fz = (gx + gy) * 1.4
    sz = (gx - gy) * 1.4
    hip = if pose == Crouch then 9 else 5
    step = case pose of
      WalkA -> 3.2
      WalkB -> -3.2
      _ -> 0
    foot = 15
    crouchedLegs =
      limb (sx * 2, hip + sy * 2, sz * 2) (sx * 2 + fx * 4, 11 + sy * 2 + fy * 4, sz * 2 + fz * 4) 2 uni
        <> limb (sx * 2 + fx * 4, 11 + sy * 2 + fy * 4, sz * 2 + fz * 4) (sx * 2 + fx * 3, foot + sy * 2 + fy * 3, sz * 2) 1.7 0x2c2620
        <> limb (0 - sx * 2, hip - sy * 2, 0 - sz * 2) (0 - sx * 2 - fx * 3, foot - sy * 2 - fy * 3, 0 - sz * 2) 1.9 uni
    standingLegs =
      limb (sx * 1.8, hip + sy * 1.8, sz * 1.8) (sx * 1.8 + fx * step, foot - 2 + sy * 1.8 + fy * step, sz * 1.8) 1.9 uni
        <> limb (0 - sx * 1.8, hip - sy * 1.8, 0 - sz * 1.8) (0 - sx * 1.8 - fx * step, foot - 2 - sy * 1.8 - fy * step, 0 - sz * 1.8) 1.9 uni
        <> ell (sx * 1.8 + fx * (step + 0.8)) (foot + sy * 1.8 + fy * step) 2.2 1.6 (sz * 1.8 + 1) 1.6 0x2c2620
        <> ell (0 - sx * 1.8 - fx * (step - 0.8)) (foot - sy * 1.8 - fy * step) 2.2 1.6 (0 - sz * 1.8 + 1) 1.6 0x2c2620
    ty = hip - 5
    hy = ty - 8
    ry = ty - 1
    bx = sx * 1.6
    by = ry + sy * 1.6
    bz = 4 + sz * 2
    upper =
      -- torso
      ell 0 (ty + 1) 4.2 5.8 1 4 uni
        <> ell (fx * 0.6) ty 4 4.6 (2 + fz * 0.6) 3.6 vest
        <> ell (0 - fx * 3.4) (ty - fy * 3.4) 2.8 3.6 (1 - fz * 3.4) 3 (shade uni 190)
        -- head
        <> ell (fx * 0.8) (hy + 1) 2.7 3 (4 + fz * 0.8) 3 skin
        <> ell (0 - fx * 0.4) (hy - 0.8) 3.4 2.8 (5 - fz * 1.6) 3.2 helm
        -- rifle and arms
        <> limb (bx - fx * 2, by - fy * 2, bz - fz * 2) (bx + fx * 9.5, by + fy * 9.5, bz + fz * 6) 0.9 0x26282a
        <> limb (bx - fx * 2.5, by - fy * 2.5 + 0.6, bz) (bx + fx * 2, by + fy * 2 + 0.6, bz + fz * 1.5) 1.2 0x4a3a28
        <> limb (sx * 4, ry - 1 + sy * 4, sz * 3 + 2) (bx + fx * 2, by + fy * 2, bz + 0.5) 1.5 uni
        <> limb (0 - sx * 4, ry - 1 - sy * 4, 2 - sz * 3) (bx + fx * 5, by + fy * 5, bz + fz * 3) 1.4 uni
        <> ell (bx + fx * 5.2) (by + fy * 5.2) 1.2 1.2 (bz + fz * 3.4) 1.4 skin

-- The strategy map ------------------------------------------------------------

-- | The size of one sector on the painted map.
sectW, sectH :: Int
sectW = 52
sectH = 46

-- | The painted island: 8x6 sectors with noise-bent coasts and relief shading.
paintMap :: Sprite
paintMap = spriteFrom w h pixel
  where
    w = sectW * 8
    h = sectH * 6
    heights :: UArray Int Float
    heights = U.listArray (0, w * h - 1) [height x y | y <- [0 .. h - 1], x <- [0 .. w - 1]]
    height x y = land * 1.05 + (n - 0.5) * 0.9 - 0.42
      where
        land = landAt (i2f x / i2f sectW - 0.5) (i2f y / i2f sectH - 0.5)
        n = fbm (i2f x / 22) (i2f y / 22) 0 77
    pixel x y
      | q < 0 = Just (if q > -0.03 then 0x9cc8c0 else mix 0x3f8a9a 0x123850 (trunc (min (0 - q) 0.6 * 420)))
      | otherwise = Just (shade base (iclamp (li + fromIntegral (hash2 x y 3 .&. 15)) 130 340))
      where
        q = heights U.! (y * w + x)
        bent axis size v = trunc (i2f v / i2f size + (noise (i2f x / 9) (i2f y / 9) 0 axis - 0.5) * 0.6)
        jx = iclamp (bent 5 sectW x) 0 7
        jy = iclamp (bent 6 sectH y) 0 5
        k = case sectorKind (jy * 8 + jx) of
          '~' -> sectorKind (iclamp (y `quot` sectH) 0 5 * 8 + iclamp (x `quot` sectW) 0 7)
          c -> c
        z0 = if x > 0 && y > 0 then heights U.! ((y - 1) * w + x - 1) else q
        li = 236 + trunc ((q - z0) * 1500)
        base
          | q < 0.07 = 0xd8c48c
          | k == 'd' && q > 0.7 = 0x9a7848
          | k == 'd' || k == 'm' = 0xb4945c
          | k == 'j' = 0x3e6430
          | otherwise = 0x6a8040

-- | How much land there is at a point, smoothed between sector centres.
landAt :: Float -> Float -> Float
landAt u v = p * (1 - b) + q * b
  where
    i = floorI u
    j = floorI v
    a = u - i2f i
    b = v - i2f j
    p = isLand i j * (1 - a) + isLand (i + 1) j * a
    q = isLand i (j + 1) * (1 - a) + isLand (i + 1) (j + 1) * a
    isLand x y
      | x < 0 || y < 0 || x > 7 || y > 5 || sectorKind (y * 8 + x) == '~' = 0
      | otherwise = 1
