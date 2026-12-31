-- | The shoot 'em up: one flying mission from take-off to the boss.
module Iron.Air
  ( Air (..), Phase (..), Foe (..), Shot (..), newAir, beginAir, stepAir, drawAir, fieldW
  ) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Array.Base
import Data.Array.ST (runSTUArray)
import Data.Bits
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Word
import Iron.Art
import Iron.Canvas
import Iron.Data
import Iron.Model
import Iron.Rng
import Iron.Types

-- | Playfield width; the rest of the screen is the cockpit panel.
fieldW :: Int
fieldW = 448

-- | Height of the scrolling ground before it repeats.
bgH :: Int
bgH = 720

data Phase = Intro | Waves | BossFight | Won | Lost deriving (Eq, Ord, Enum, Show)

data Foe = Foe
  { fK :: ShipSprite
  , fX, fY, fVx, fVy :: Float
  , fHp, fMax, fT :: Int
  , fSeed :: Float
  , fFlash :: Int
  , fR :: Float
  }

data ShotKind
  = Pulse | Pellet | Lance | Rocket | Wave | Dart | Plasma -- ours
  | Orb | Needle | Missile -- theirs
  deriving (Eq)

data Shot = Shot {hX, hY, hVx, hVy :: Float, hDmg :: Int, hK :: ShotKind, hT :: Int, hDead :: Bool}

data SparkKind = Ember Int | Smoke | Flash | Shockwave deriving (Eq)

data Spark = Spark {kX, kY, kVx, kVy :: Float, kLife, kMax :: Int, kK :: SparkKind, kSize :: Float}

data Drop = Drop {dX, dY :: Float, dK :: ShipSprite, dT :: Int}

data Air = Air
  { aPhase :: Phase
  , aT, aLen :: Int
  , aX, aY, aTilt :: Float
  , aHull, aMaxHull :: Int
  , aShield, aMaxShield, aPower, aRegen :: Float
  , aShip :: Ship
  , aBoost, aBombs, aCool, aPodCool, aSafe, aSince, aCash, aKills, aHard :: Int
  , aKind :: Char
  , aBoss :: Bool
  , aNext, aShake, aFlash :: Int
  , aPaused :: Bool
  , aFoes :: Seq Foe
  , aMine, aTheirs :: Seq Shot
  , aSparks :: Seq Spark
  , aDrops :: Seq Drop
  , aBg :: UArray Int Word32
  , aCloud :: UArray Int Word8
  , aRng :: Rng
  , aSnd :: Seq Sfx -- ^ sounds to play this frame
  }

type Fly = State Air

newAir :: Air
newAir =
  Air
    { aPhase = Intro, aT = 0, aLen = 0, aX = 224, aY = 300, aTilt = 0, aHull = 1, aMaxHull = 1, aShield = 0, aMaxShield = 1
    , aPower = 0, aRegen = 0, aShip = newShip {pBombs = 0}, aBoost = 0, aBombs = 0, aCool = 0, aPodCool = 0, aSafe = 0
    , aSince = 0, aCash = 0, aKills = 0, aHard = 0, aKind = 'f', aBoss = False, aNext = 0, aShake = 0, aFlash = 0
    , aPaused = False, aFoes = Seq.empty, aMine = Seq.empty, aTheirs = Seq.empty, aSparks = Seq.empty, aDrops = Seq.empty
    , aBg = listArray (0, -1) [], aCloud = listArray (0, -1) [], aRng = newRng 0, aSnd = Seq.empty
    }

-- | Sets up a mission. The hardness grows with distance, missile cover and difficulty.
beginAir :: Ship -> Char -> Int -> Bool -> Word32 -> Air
beginAir s kind hard raid seed =
  newAir
    { aLen = if raid then 1900 else 2500 + hard * 40
    , aY = 420
    , aShip = s
    , aMaxHull = maxHull
    , aHull = max (maxHull * pHull s `quot` 100) 25
    , aMaxShield = maxShield
    , aShield = maxShield
    , aPower = 100
    , aRegen = 0.62 + i2f (pGen s) * 0.30
    , aBombs = pBombs s
    , aSafe = 60
    , aHard = hard
    , aKind = kind
    , aBoss = not raid
    , aNext = 90
    , aBg = bg
    , aCloud = cloud
    }
  where
    maxHull = 70 + pArmor s * 40
    maxShield = 30 + i2f (pShield s) * 25
    (bg, cloud) = paintGround kind seed

-- | The scrolling ground for a kind of sector, and the cloud density above it.
paintGround :: Char -> Word32 -> (UArray Int Word32, UArray Int Word8)
paintGround kind seed = (ground, clouds)
  where
    size = fieldW * bgH
    dry = kind == 'd' || kind == 'm'
    sea
      | kind `elem` "Htf" = 0.44
      | dry = 0.22
      | otherwise = 0.38 :: Float
    lo
      | dry = 0xc09c60
      | kind == 'j' = 0x2c5228
      | otherwise = 0x567038
    hi
      | dry = 0x84603c
      | kind == 'j' = 0x4a7a34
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
      when (kind `elem` "tCasm") $ forM_ [0 .. 45] $ \n -> do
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

-- Rules -----------------------------------------------------------------------

draw' :: (Rng -> (a, Rng)) -> Fly a
draw' f = state $ \a -> let (v, r) = f (aRng a) in (v, a {aRng = r})

unit' :: Fly Float
unit' = draw' unitR

below' :: Int -> Fly Int
below' = draw' . belowR

spread' :: Float -> Fly Float
spread' = draw' . spreadR

snd' :: Sfx -> Fly ()
snd' k = modify' $ \a -> a {aSnd = aSnd a |> k}

spark :: Spark -> Fly ()
spark s = modify' $ \a -> a {aSparks = aSparks a |> s}

shotAt :: Float -> Float -> Float -> Float -> Int -> ShotKind -> Shot
shotAt x y vx vy dmg k = Shot x y vx vy dmg k 0 False

fireMine, fireTheirs :: Shot -> Fly ()
fireMine s = modify' $ \a -> a {aMine = aMine a |> s}
fireTheirs s = modify' $ \a -> a {aTheirs = aTheirs a |> s}

isBoss :: ShipSprite -> Bool
isBoss k = k == SBoss || k == SFort

spawn :: ShipSprite -> Float -> Float -> Float -> Float -> Fly ()
spawn k x y vx vy = do
  seed <- unit'
  modify' $ \a ->
    let hp = base * (10 + aHard a) `quot` 10
     in a {aFoes = aFoes a |> Foe k x y vx vy hp hp 0 seed 0 radius}
  where
    (base, radius) = case k of
      SDrone -> (14, 9)
      SFighter -> (30, 12)
      SBomber -> (90, 19)
      SDart -> (12, 8)
      SGunship -> (130, 17)
      STurret -> (60, 12)
      _ -> (1500, 60)

wave :: Fly ()
wave = do
  hard <- gets aHard
  roll <- below' (6 + min hard 6)
  x <- (\u -> 60 + u * 328) <$> unit'
  let right = x > 224
      go
        | roll <= 1 = forM_ [0 .. 4] $ \i -> spawn SDrone (x + i2f (i - 2) * 26) (-16 - i2f (abs (i - 2)) * 18) 0 1.7
        | roll == 2 = forM_ [0 .. 5] $ \i -> do
            u <- unit'
            spawn SDrone (if right then 470 + i2f i * 26 else -22 - i2f i * 26) (40 + u * 30) (if right then -2 else 2) 0.35
        | roll == 3 = forM_ [0 .. 3] $ \i -> do
            u <- unit'
            spawn SDart (50 + u * 348) (-20 - i2f i * 34) 0 2.4
        | roll <= 5 = forM_ [0 .. 2] $ \i -> spawn SFighter (x + i2f (i - 1) * 46) (-20 - i2f i * 22) 0 1.9
        | roll <= 7 = do
            spawn SBomber x (-26) 0 0.7
            forM_ [0, 1] $ \i -> spawn SDrone (x + i2f (i * 2 - 1) * 46) (-40) 0 1.2
        | roll <= 9 = spawn SGunship x (-26) 0 1.2
        | otherwise = do
            spawn SGunship 110 (-26) 0 1.2
            spawn SGunship 338 (-26) 0 1.2
            forM_ [0 .. 2] $ \i -> spawn SDart (100 + i2f i * 124) (-60) 0 2.4
  go
  turret <- draw' (chanceR (36 + hard * 3))
  when turret $ do
    u <- unit'
    spawn STurret (40 + u * 368) (-16) 0 1

boom :: Float -> Float -> Float -> Fly ()
boom x y k = do
  n <- gets (Seq.length . aSparks)
  unless (n > 420) $ do
    replicateM_ (trunc (k * 7) + 4) $ do
      an <- (* 6.283) <$> unit'
      v <- (* (1 + k * 0.7)) <$> unit'
      m <- (16 +) <$> below' 22
      sx <- spread' (k * 4)
      sy <- spread' (k * 4)
      kind <- below' 3
      u <- unit'
      spark (Spark (x + sx) (y + sy) (cosf an * v) (sinf an * v + 0.4) m m (Ember kind) (3 + u * k * 4))
    spark (Spark x y 0 0.4 18 18 Flash (k * 12))

hurt :: Int -> Fly ()
hurt dmg = do
  a <- get
  unless (aSafe a > 0 || aPhase a >= Won) $ do
    let sh = aShield a - i2f dmg
        (shield, through)
          | aShield a <= 0 = (aShield a, i2f dmg)
          | sh < 0 = (0, 0 - sh)
          | otherwise = (sh, 0)
        flash = if aShield a > 0 then 5 else aFlash a
    put a {aSince = 0, aShield = shield, aFlash = flash}
    if through > 0
      then do
        modify' $ \b -> b {aHull = aHull b - trunc through, aShake = 9}
        snd' SfxHurt
      else snd' SfxHit
    dead <- gets ((<= 0) . aHull)
    when dead $ do
      modify' $ \b -> b {aHull = 0, aPhase = Lost, aT = 0}
      replicateM_ 5 $ do
        dx <- spread' 16
        dy <- spread' 16
        boom (aX a + dx) (aY a + dy) 3.5
      snd' SfxBigBoom

-- | The current gun level, counting power orbs caught this flight.
gunLevel :: Air -> Int
gunLevel a = min (pGunLv (aShip a) + aBoost a) 7

fire :: Fly ()
fire = do
  a <- get
  let g = pGun (aShip a)
      lv = gunLevel a
      cost = i2f (gDrain (gun g)) * (1 + i2f lv * 0.07)
      x = aX a
      y = aY a - 16
      off i n = i2f i - i2f (n - 1) / 2
  unless (aCool a > 0 || aPower a < cost) $ do
    put a {aCool = gRate (gun g), aPower = aPower a - cost}
    case g of
      0 -> do
        let n = 1 + (lv + 1) `quot` 2
        forM_ [0 .. n - 1] $ \i -> fireMine (shotAt (x + off i n * 7) y 0 (-9) (7 + lv) Pulse)
        snd' SfxShot
      1 -> do
        let n = 3 + lv `quot` 2 * 2
        forM_ [0 .. n - 1] $ \i -> do
          let s = off i n
          fireMine (shotAt (x + s * 3) y (s * 1.1) (-8 + abs s * 0.25) (6 + lv) Pellet)
        snd' SfxShot
      2 -> fireMine (shotAt x y 0 (-14) (9 + lv * 4) Lance) >> snd' SfxLaser
      3 -> do
        let n = 1 + lv `quot` 2
        forM_ [0 .. n - 1] $ \i -> fireMine (shotAt (x + off i n * 13) (y + 6) 0 (-3) (34 + lv * 5) Rocket)
        snd' SfxRocket
      _ -> fireMine (shotAt x y 0 (-7) (13 + lv * 4) Wave) >> snd' SfxLaser

pods :: Fly ()
pods = do
  a <- get
  let pod = pPod (aShip a)
      y = aY a + 2
      both cool f = do
        forM_ [-1, 1] $ \s -> fireMine (f s (aX a + s * 24))
        modify' $ \b -> b {aPodCool = cool}
  unless (aPodCool a > 0) $ case pod of
    1 -> both 8 (\_ x -> shotAt x y 0 (-11) 5 Pellet)
    2 -> both 34 (\s x -> shotAt x y (s * 1.8) (-3) 16 Dart)
    3 -> both 26 (\s x -> shotAt x y (s * 0.4) (-5) 24 Plasma)
    _ -> pure ()

-- | The living foe nearest to a point.
nearest :: Air -> Float -> Float -> Maybe Foe
nearest a x y = snd (foldl' pick (1.0e9, Nothing) (aFoes a))
  where
    pick (bd, best) f
      | fY f > 0 && fHp f > 0 && d < bd = (d, Just f)
      | otherwise = (bd, best)
      where
        !d = (fX f - x) * (fX f - x) + (fY f - y) * (fY f - y)

-- | Fires at the player from a point.
aim :: Float -> Float -> Float -> Float -> Int -> ShotKind -> Fly ()
aim x y speed sprd dmg k = do
  a <- get
  let an = atan2f (aY a - y) (aX a - x) + sprd
  fireTheirs (shotAt x y (cosf an * speed) (sinf an * speed) dmg k)

bomb :: Fly ()
bomb = do
  a <- get
  unless (aBombs a <= 0 || aPhase a >= Won) $ do
    put a {aBombs = aBombs a - 1, aTheirs = Seq.empty, aShake = 24, aSafe = max (aSafe a) 50
          , aFoes = mapS (\f -> f {fHp = fHp f - 160, fFlash = 8}) (aFoes a)}
    spark (Spark (aX a) (aY a - 60) 0 0 34 34 Shockwave 260)
    snd' SfxBigBoom

setPhase :: Phase -> Fly ()
setPhase p = modify' $ \a -> a {aPhase = p, aT = 0}

-- | One 60 Hz tick.
stepAir :: Input -> Fly ()
stepAir i = do
  when (hit i (letter 'P') || hit i kEsc) $ modify' $ \a -> a {aPaused = not (aPaused a)}
  paused <- gets aPaused
  unless paused $ do
    modify' $ \a ->
      a {aT = aT a + 1, aShake = dec (aShake a), aFlash = dec (aFlash a), aSafe = dec (aSafe a), aCool = dec (aCool a), aPodCool = dec (aPodCool a)}
    phase <- gets aPhase
    case phase of
      Intro -> do
        modify' $ \a -> a {aY = aY a - 2}
        there <- gets ((<= 300) . aY)
        when there (setPhase Waves)
      Won -> modify' $ \a -> a {aY = aY a - (1 + i2f (aT a) * 0.06)}
      Lost -> pure ()
      _ -> pilot i
    phase' <- gets aPhase
    when (phase' == Waves) waves
    moveFoes
    moveShots
    moveRest
    a <- get
    when (aPhase a == Lost && aT a < 60 && aT a `rem` 8 == 0) $ do
      dx <- spread' 18
      dy <- spread' 18
      boom (aX a + dx) (aY a + dy) 2.4
      snd' SfxBoom
  where
    dec n = if n > 0 then n - 1 else n

pilot :: Input -> Fly ()
pilot i = do
  modify' $ \a ->
    let (vx, vy) = velocity a
     in a {aX = min (max (aX a + vx) 16) 432, aY = min (max (aY a + vy) 30) 338, aTilt = aTilt a + (vx - aTilt a) * 0.2}
  when (down i kSpace || iHeld i) (fire >> pods)
  when (hit i (letter 'B') || hit i kCtrl || iRclick i) bomb
  modify' $ \a ->
    let since = aSince a + 1
        mended = min (aShield a + 0.16 + i2f (pShield (aShip a)) * 0.05) (aMaxShield a)
     in a {aPower = min (aPower a + aRegen a) 100, aSince = since, aShield = if since > 80 then mended else aShield a}
  where
    either' k c = down i k || down i (letter c)
    axis neg pos = (if neg then -1 else 0) + (if pos then 1 else 0) :: Float
    velocity a
      | iHeld i && iMx i < fieldW = (cap (i2f (iMx i) - aX a), cap (i2f (iMy i) - 24 - aY a))
      | otherwise = (kx * sp, ky * sp)
    cap v = min (max v (-3.8)) 3.8
    kx = axis (either' kLeft 'A') (either' kRight 'D')
    ky = axis (either' kUp 'W') (either' kDown 'S')
    sp = (if down i kShift then 1.7 else 3.5) * (if kx /= 0 && ky /= 0 then 0.72 else 1)

waves :: Fly ()
waves = do
  modify' $ \a -> a {aNext = aNext a - 1}
  a <- get
  when (aNext a <= 0 && aT a < aLen a) $ do
    wave
    n <- below' 40
    modify' $ \b -> b {aNext = max (116 - aHard b * 4) 62 + n}
  b <- get
  when (aT b >= aLen b && Seq.null (aFoes b)) $
    if aBoss b
      then do
        setPhase BossFight
        modify' $ \c -> c {aTheirs = Seq.empty}
        spawn (if aKind b `elem` "sCt" then SFort else SBoss) 224 (-70) 0 0.8
        snd' SfxAlarm
      else setPhase Won >> snd' SfxPower

moveFoes :: Fly ()
moveFoes = do
  a0 <- get
  let dmg = 9 + aHard a0
      armed = aPhase a0 < Won
      loop n = do
        foes <- gets aFoes
        when (n < Seq.length foes) $ do
          f <- foeActs dmg armed (tick (Seq.index foes n)) >>= ram armed
          if fHp f <= 0
            then foeDies f >> remove n >> loop n
            else
              if fY f > 400 || fY f < -260 || fX f < -240 || fX f > 690
                then remove n >> loop n
                else modify' (\a -> a {aFoes = Seq.update n f (aFoes a)}) >> loop (n + 1)
  loop 0
  where
    remove n = modify' $ \a -> a {aFoes = swapRemove n (aFoes a)}
    tick f = f {fT = fT f + 1, fFlash = if fFlash f > 0 then fFlash f - 1 else fFlash f}

-- | Movement and shooting of one foe.
foeActs :: Int -> Bool -> Foe -> Fly Foe
foeActs dmg armed f = case fK f of
  SDrone -> do
    let g = f {fX = fX f + (fVx f + sinf (t * 0.06 + fSeed f * 6) * 1.3), fY = fY f + fVy f}
    when (armed && every 130 60 && fY g > 0) $ aim (fX g) (fY g) 2.1 0 dmg Orb
    pure g
  SFighter -> do
    let g
          | fY f < 100 + fSeed f * 60 = f {fY = fY f + fVy f}
          | otherwise = f {fX = fX f + (if fSeed f > 0.5 then 1.6 else -1.6), fY = fY f + (0.5 + t * 0.006)}
    when (armed && every 70 45 && fY g > 0 && fY g < 280) $
      forM_ [-0.08, 0.08] $ \s -> aim (fX g) (fY g + 8) 3 s dmg Needle
    pure g
  SBomber -> do
    let g = f {fY = fY f + fVy f, fX = fX f + sinf (t * 0.02) * 0.5}
    when (armed && every 80 40 && fY g > 0 && fY g < 300) $
      forM_ [0 .. 4] $ \q -> aim (fX g) (fY g + 12) 1.9 (i2f (q - 2) * 0.24) dmg Orb
    pure g
  SDart -> do
    px <- gets aX
    let vx = if fY f < 120 then fVx f + min (max ((px - fX f) * 0.0016) (-0.12)) 0.12 else fVx f
        vy = fVy f + 0.03
    pure f {fVx = vx, fVy = vy, fX = fX f + vx, fY = fY f + vy}
  SGunship -> do
    let g0
          | fY f < 74 + fSeed f * 40 = f {fY = fY f + fVy f}
          | otherwise = f {fX = fX f + sinf (t * 0.018 + fSeed f * 6) * 1.7}
        g = if fT f > 900 then g0 {fY = fY g0 - 3} else g0
        c = fT f `rem` 110
    when (armed && fY g > 10 && c > 60 && c < 90 && c `rem` 7 == 0) $ do
      s <- spread' 0.12
      aim (fX g) (fY g + 18) 3.2 s dmg Needle
    hard <- gets aHard
    when (armed && c == 20 && fY g > 10 && hard > 4) $ fireTheirs (shotAt (fX g) (fY g + 14) 0 1.2 (dmg * 2) Missile)
    pure g
  STurret -> do
    let g = f {fY = fY f + 1}
    when (armed && every 90 30 && fY g > 0 && fY g < 290) $ aim (fX g) (fY g) 2.4 0 dmg Orb
    pure g
  _ -> do
    let g
          | fY f < 72 = f {fY = fY f + fVy f}
          | otherwise = f {fX = 224 + sinf (t * 0.012) * 110}
        rage = fHp f * 3 < fMax f
        c = fT f `rem` 420
    hard <- gets aHard
    when (armed && fY g > 60) $ do
      when (c < 150 && c `rem` (if rage then 22 else 34) == 0) $
        forM_ [0 .. 6] $ \q -> aim (fX g) (fY g + 34) 2.2 (i2f (q - 3) * 0.17) dmg Orb
      when (c >= 170 && c < 290 && c `rem` 5 == 0) $
        forM_ [0 .. if rage then 3 else 2] $ \q -> do
          let b = t * 0.13 + i2f q * 2.094
          fireTheirs (shotAt (fX g) (fY g + 20) (cosf b * 2.1) (sinf b * 2.1) dmg Orb)
      when (c >= 310 && c `rem` 26 == 0) $ do
        aim (fX g - 52) (fY g + 24) 3.4 0 dmg Needle
        aim (fX g + 52) (fY g + 24) 3.4 0 dmg Needle
        when (hard > 3) $ do
          s <- spread' 50
          fireTheirs (shotAt (fX g + s) (fY g + 30) 0 1.2 (dmg * 2) Missile)
      when (c == 400) $ forM_ [0 .. 1 + hard `quot` 4] $ \q -> spawn SDart (80 + i2f q * 90) (-20) 0 2
    pure g
  where
    t = i2f (fT f)
    every n k = fT f `rem` n == k

-- | Ramming the player; ground turrets are out of reach.
ram :: Bool -> Foe -> Fly Foe
ram armed f = do
  a <- get
  let reachY = if isBoss (fK f) then 34 else fR f
      touching = abs (fX f - aX a) < fR f + 8 && abs (fY f - aY a) < reachY + 9
  if armed && fK f /= STurret && aPhase a /= Intro && touching && aSafe a == 0
    then do
      hurt 18
      modify' $ \b -> b {aSafe = max (aSafe b) 24}
      pure f {fHp = fHp f - 40, fFlash = 6}
    else pure f

foeDies :: Foe -> Fly ()
foeDies f = do
  modify' $ \a -> a {aKills = aKills a + 1, aCash = aCash a + bounty}
  if isBoss (fK f)
    then do
      replicateM_ 14 $ do
        dx <- spread' 64
        dy <- spread' 34
        boom (fX f + dx) (fY f + dy) 4
      setPhase Won
      modify' $ \a -> a {aShake = 40, aTheirs = Seq.empty, aSafe = 400, aFoes = mapS (\o -> o {fHp = 0}) (aFoes a)}
      snd' SfxBigBoom
    else do
      boom (fX f) (fY f) (fR f / 7)
      snd' SfxBoom
      roll <- below' 100
      let heavy = fK f == SBomber || fK f == SGunship
          found
            | heavy = Just (if roll < 40 then SPower else if roll < 65 then SRepair else SCash)
            | roll < 16 = Just SCash
            | roll < 19 = Just SRepair
            | roll < 23 = Just SPower
            | otherwise = Nothing
      forM_ found $ \k -> modify' $ \a -> a {aDrops = aDrops a |> Drop (fX f) (fY f) k 0}
  where
    bounty = case fK f of
      SDrone -> 6
      SFighter -> 14
      SBomber -> 35
      SDart -> 8
      SGunship -> 50
      STurret -> 25
      _ -> 400

moveShots :: Fly ()
moveShots = do
  mine <- gets aMine
  mine' <- traverse moveMine mine
  modify' $ \a -> a {aMine = Seq.filter (not . hDead) mine'}
  theirs <- gets aTheirs
  theirs' <- traverse moveTheirs theirs
  modify' $ \a -> a {aTheirs = Seq.filter (not . hDead) theirs'}

moveMine :: Shot -> Fly Shot
moveMine s0 = do
  a <- get
  let steered = case hK s0 of
        Rocket -> s0 {hVy = hVy s0 - 0.35}
        Dart -> case nearest a (hX s0) (hY s0) of
          Just f ->
            let dx = fX f - hX s0
                dy = fY f - hY s0
                d = max (sqrt (dx * dx + dy * dy)) 1
             in s0 {hVx = hVx s0 * 0.88 + dx / d * 0.95, hVy = hVy s0 * 0.88 + dy / d * 0.95}
          Nothing -> s0 {hVy = hVy s0 - 0.2}
        _ -> s0
      t = hT s0 + 1
      s1 = steered {hT = t, hX = hX s0 + hVx steered, hY = hY s0 + hVy steered}
      w = case hK s0 of
        Wave -> 8 + i2f t * 0.9
        Plasma -> 7
        _ -> 3
      (s2, foes) = foldl' (strike w) (s1, Seq.empty) (aFoes a)
  put a {aFoes = foes}
  when (hDead s2) $
    if hK s2 == Rocket || hK s2 == Dart
      then boom (hX s2) (hY s2) 1
      else when (Seq.length (aSparks a) < 400) $ do
        vx <- spread' 1.5
        spark (Spark (hX s2) (hY s2) vx 1 8 8 (Ember 1) 5)
  let out = hY s2 < -20 || hX s2 < -20 || hX s2 > 470 || hY s2 > 380 || t > 200
  pure $! s2 {hDead = hDead s2 || out}
  where
    strike w (!s, !acc) f
      | not (hDead s) && fHp f > 0 && abs (fX f - hX s) < fR f + w && abs (fY f - hY s) < reachY + 4 =
          -- lances and waves pierce small craft but lose bite
          let pierces = (hK s == Lance || hK s == Wave) && not (isBoss (fK f))
              dmg = if pierces then hDmg s * 2 `quot` 3 else hDmg s
              !f' = f {fHp = fHp f - hDmg s, fFlash = 3}
           in (s {hDmg = dmg, hDead = not pierces || dmg < 4}, acc |> f')
      | otherwise = (s, acc |> f)
      where
        reachY = if isBoss (fK f) then 36 else fR f + 3

moveTheirs :: Shot -> Fly Shot
moveTheirs s0 = do
  a <- get
  let t = hT s0 + 1
      s1 = s0 {hT = t}
      s2
        | hK s1 == Missile && t < 110 =
            let dx = aX a - hX s1
                dy = aY a - hY s1
                d = max (sqrt (dx * dx + dy * dy)) 1
             in s1 {hVx = hVx s1 * 0.96 + dx / d * 0.12, hVy = hVy s1 * 0.96 + dy / d * 0.12}
        | otherwise = s1
  when (hK s2 == Missile && t `rem` 4 == 0 && Seq.length (aSparks a) < 300) $
    spark (Spark (hX s2) (hY s2) 0 0 16 16 Smoke 3)
  let s3 = s2 {hX = hX s2 + hVx s2, hY = hY s2 + hVy s2}
      struck = abs (hX s3 - aX a) < 6 && abs (hY s3 - aY a) < 8 && aSafe a == 0 && aPhase a < Won && aPhase a /= Intro
      out = hY s3 < -30 || hY s3 > 380 || hX s3 < -30 || hX s3 > 478 || t > 500
  when struck $ hurt (hDmg s3)
  pure $! s3 {hDead = struck || out}

moveRest :: Fly ()
moveRest = do
  modify' $ \a -> a {aSparks = Seq.filter ((> 0) . kLife) (mapS drift (aSparks a))}
  loop 0
  where
    drift s = s {kLife = kLife s - 1, kX = kX s + kVx s, kY = kY s + kVy s, kVx = kVx s * 0.95, kVy = kVy s * 0.95}
    loop n = do
      a <- get
      when (n < Seq.length (aDrops a)) $ do
        let d0 = Seq.index (aDrops a) n
            t = dT d0 + 1
            y1 = dY d0 + 1.1
            x1 = dX d0 + sinf (i2f t * 0.07) * 0.6
            dx = aX a - x1
            dy = aY a - y1
            q = sqrt (dx * dx + dy * dy)
            flying = aPhase a < Lost
            pulled = q < 60 && flying
            x2 = if pulled then x1 + dx / max q 1 * 2.4 else x1
            y2 = if pulled then y1 + dy / max q 1 * 2.4 else y1
            remove = modify' $ \b -> b {aDrops = swapRemove n (aDrops b)}
        if q < 18 && flying
          then collect (dK d0) >> remove >> loop n
          else
            if y2 > 380
              then remove >> loop n
              else do
                modify' $ \b -> b {aDrops = Seq.update n d0 {dX = x2, dY = y2, dT = t} (aDrops b)}
                loop (n + 1)
    collect k = case k of
      SCash -> do
        extra <- below' 30
        modify' $ \a -> a {aCash = aCash a + 30 + extra}
        snd' SfxCash
      SPower -> modify' (\a -> a {aBoost = min (aBoost a + 1) 3}) >> snd' SfxPower
      SRepair -> modify' (\a -> a {aHull = min (aHull a + 25) (aMaxHull a), aShield = aMaxShield a}) >> snd' SfxPower
      _ -> pure ()

-- Drawing ---------------------------------------------------------------------

scenery :: Air -> Canvas -> Int -> IO ()
scenery a c scroll = when (numElements (aBg a) > 0) $
  range 0 screenH $ \y -> do
    let !by = ((y + off) `rem` bgH) * fieldW
        !cy = ((y + co) `rem` bgH) * fieldW
        !o = y * screenW
    range 0 fieldW $ \x -> do
      let !p = unsafeAt (aBg a) (by + x)
          !w = fromIntegral (unsafeAt (aCloud a) (cy + x)) :: Int
      pokePx c (o + x) (if w > 0 then mix p 0xdfe8f0 w else p)
  where
    !off = (bgH - scroll `rem` bgH) `rem` bgH
    !co = (bgH - (scroll * 9 `quot` 4) `rem` bgH) `rem` bgH

drawAir :: Air -> Art -> Canvas -> Int -> IO ()
drawAir a art c0 ticks = do
  scenery a c0 ticks
  let c = clip c0 0 0 fieldW screenH
      half = fieldW `quot` 2
      sh = if aShake a > 0 then (aShake a `rem` 4 - 2) * min (aShake a) 12 `quot` 6 else 0
      px = trunc (aX a) + sh
      py = trunc (aY a)
      hull = ship art (if abs (aTilt a) > 1.6 then SBank else SPlayer)
      phase = aPhase a
  forM_ (aFoes a) $ \f ->
    if fK f == STurret
      then do
        let fx = trunc (fX f) + sh
            fy = trunc (fY f)
            an = atan2f (aY a - fY f) (aX a - fX f)
        blitC c (ship art STurret) fx fy 0xffffff (fFlash f * 50)
        forM_ [-1, 0, 1] $ \k -> line c (fx + k) fy (fx + k + trunc (cosf an * 13)) (fy + trunc (sinf an * 13)) 0x24281e
      else do
        let s = ship art (fK f)
        shadow c s (trunc (fX f) - sprW s `quot` 2 + 14) (trunc (fY f) - sprH s `quot` 2 + 22) 0 80
  when (phase /= Lost) $ shadow c hull (px - 17 + 14) (py - 18 + 22) 0 80
  forM_ (aFoes a) $ \f -> when (fK f /= STurret) $ do
    blitC c (ship art (fK f)) (trunc (fX f) + sh) (trunc (fY f)) 0xffffff (fFlash f * 60)
    when (isBoss (fK f) && fHp f * 3 < fMax f && ticks `rem` 6 < 3) $ glow c (trunc (fX f) + 30) (trunc (fY f) - 8) 14 0xff5010
  forM_ (aDrops a) $ \d -> do
    glow c (trunc (dX d)) (trunc (dY d)) (14 + dT d `quot` 6 `rem` 4) 0x504018
    blitC c (ship art (dK d)) (trunc (dX d)) (trunc (dY d)) 0 0
  forM_ (aMine a) (drawShot c sh)
  when (phase /= Lost) $ do
    when (phase /= BossFight || even ticks || aSafe a == 0) $ do
      let fl = 8 + ticks `rem` 3 * 2
      glow c (px - 6) (py + 17) fl 0x3070ff
      glow c (px + 6) (py + 17) fl 0x3070ff
    blitC c hull px py 0xff4020 (if aShield a <= 0 && aSince a < 10 then 140 else 0)
    when (pPod (aShip a) > 0) $ forM_ [-24, 24] $ \dx -> blitC c (ship art SPod) (px + dx) (py + 4) 0 0
    when (aFlash a > 0) $ ring c px py 21 0x60c0ff >> ring c px py 22 0x2060c0
  forM_ (aSparks a) (drawSpark c sh)
  forM_ (aTheirs a) (drawShot c sh)
  when (phase == BossFight) $ do
    forM_ (aFoes a) $ \f -> when (isBoss (fK f)) $ do
      textC c half 5 (if fK f == SFort then "SIEGE PLATFORM" else "ASSAULT CARRIER") 0xffc0a0
      bar c 84 15 280 7 (fHp f) (fMax f) 0xd03828
    when (aT a < 130 && even (aT a `quot` 12)) $ bigC c half 150 "WARNING" 4 0xffe070 0xd02010
  when (phase == Intro) $ do
    bigC c half 120 "GOOD HUNTING" 3 0xe0f0ff 0x4070b0
    textC c half 160 "Arrows/WASD or hold mouse: fly and fire   Space: fire   B: bomb" 0xffffff
  when (phase == Won) $ bigC c half 130 "AIRSPACE CLEAR" 3 0xf0ffd0 0x50a030
  when (phase == Lost) $ bigC c half 130 "GOING DOWN" 4 0xffd0a0 0xc02010
  when (aPaused a) $ do
    rectMix c 0 0 fieldW screenH 0 130
    bigC c half 150 "PAUSED" 4 0xffffff 0x708090
    textC c half 190 "P or Esc to resume" 0xffffff
  cockpit a c0
  where
    drawShot c sh s = do
      let x = trunc (hX s) + sh
          y = trunc (hY s)
      case hK s of
        Pulse -> rect c (x - 1) (y - 6) 3 11 0x40b0ff >> rect c x (y - 6) 1 11 0xf0ffff
        Pellet -> rect c (x - 1) (y - 3) 2 6 0xffc040 >> dot c x (y - 3) 0xffffff
        Lance -> do
          rect c (x - 2) (y - 14) 5 26 0x9030ff
          rect c (x - 1) (y - 14) 3 26 0xd0a0ff
          rect c x (y - 14) 1 26 0xffffff
        Rocket -> blitC c (ship art SRocket) x y 0 0 >> glow c x (y + 9) 7 0xff8020
        Wave -> do
          let w = 8 + hT s
          upto (-w) w $ \q -> do
            let yy = y + q * q `quot` (w + 6)
            dotAdd c (x + q) yy 0x30ff80
            dotAdd c (x + q) (yy + 1) 0x60ffb0
            dotAdd c (x + q) (yy + 2) 0x208050
        Dart -> glow c x y 6 0xff9030 >> rect c (x - 1) (y - 2) 2 5 0xffffff
        Plasma -> glow c x y 11 0x20a0ff >> disc c x y 3 3 0xe0ffff
        Orb -> glow c x y 8 0xff2060 >> disc c x y 3 3 0xff70a0 >> disc c x y 1 1 0xffffff
        Needle -> do
          let tx = trunc (hVx s * 2.6)
              ty = trunc (hVy s * 2.6)
          line c x y (x - tx) (y - ty) 0xff9020
          line c (x + 1) y (x + 1 - tx) (y - ty) 0xffe090
          disc c x y 2 2 0xffffe0
        Missile -> glow c x y 9 0xff6010 >> disc c x y 3 4 0xe0e0e0 >> disc c x y 2 2 0xff3010
    drawSpark c sh s = do
      let x = trunc (kX s) + sh
          y = trunc (kY s)
          u = kLife s * 256 `quot` kMax s
      case kK s of
        Flash -> glow c x y (trunc (kSize s * (0.5 + i2f u / 512))) (shade 0xffc070 u)
        Shockwave -> do
          rectMix c 0 0 fieldW screenH 0xffffff (u `quot` 2)
          ring c x y (trunc (i2f (256 - u) * 1.4)) 0xffffff
        Smoke -> discMix c x y 3 3 0xb0b0b0 (u `quot` 3)
        Ember k -> do
          let r = trunc (kSize s * (0.4 + i2f u / 420))
          if u > 110
            then glow c x y (r + 2) (if k == 0 then 0xff7018 else 0xffb030)
            else discMix c x y r r 0x302824 u

cockpit :: Air -> Canvas -> IO ()
cockpit a c = do
  panel c fieldW 0 (screenW - fieldW) screenH
  textC c (fieldW + 96) 10 "GUNSHIP ALBATROSS" 0xffd890
  rect c x 21 164 1 0x53687a
  text c x 30 "SHIELD" 0x80c8ff
  bar c x 40 164 10 (trunc (aShield a)) (trunc (aMaxShield a)) 0x3890e8
  text c x 58 "HULL" 0xffa080
  textR c (x + 164) 58 (show (aHull a) ++ "/" ++ show (aMaxHull a)) 0xffa080
  bar c x 68 164 10 (aHull a) (aMaxHull a) (if aHull a * 3 < aMaxHull a then 0xe03020 else 0xd08030)
  text c x 86 "GENERATOR" 0xb0ff90
  bar c x 96 164 10 (trunc (aPower a)) 100 0x58c040
  panel c (x - 4) 118 172 62
  text c (x + 4) 126 "FRONT GUN" 0x8fa3b8
  text c (x + 4) 137 (gName (gun (pGun s))) 0xffffff
  forM_ [0 .. 6] $ \k ->
    rect c (x + 4 + k * 14) 149 12 5 $
      if k >= gunLevel a then 0x202830 else if k < pGunLv s then 0xffb030 else 0xff60ff
  text c (x + 4) 163 (podName (pPod s)) 0xc0d0e0
  text c x 194 "BOMBS" 0x8fa3b8
  forM_ [0 .. aBombs a - 1] $ \k -> disc c (x + 48 + k * 14) 197 4 5 0xe04838
  text c x 214 "SALVAGE" 0x8fa3b8
  textR c (x + 164) 214 ("$" ++ show (aCash a)) 0xffe070
  text c x 230 "KILLS" 0x8fa3b8
  textR c (x + 164) 230 (show (aKills a)) 0xffffff
  text c x 252 "DISTANCE TO TARGET" 0x8fa3b8
  bar c x 263 164 7 (case aPhase a of Waves -> aT a; Intro -> 0; _ -> aLen a) (aLen a) 0xc0c0c0
  zipWithM_
    (\y l -> text c x y l 0x6f8294)
    [288, 299 ..]
    ["Space / hold mouse  fire", "B / right click     bomb", "Shift               slow", "P                  pause", "M                  music"]
  where
    x = fieldW + 14
    s = aShip a
