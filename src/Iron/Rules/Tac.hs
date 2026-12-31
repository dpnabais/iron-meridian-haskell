-- | The rules of the ground battle: terrain, sight, cover, shooting, movement and the regime's AI.
--
-- Everything here is pure. A battle is a 'Tac' value and actions run in 'State'.
module Iron.Rules.Tac
  ( Tac (..), Unit (..), Team (..), Outcome (..), Act (..), Tracer (..), Lob (..), Blast (..), Float' (..), Battle
  , newTac, mapN, cell, onMap, solid, unit, unitList
  , buildTac, deploy, enlist, los, dist, sees, cover, chance, shotAp, maxAp, grenadeAp, grenadeRange, stepCost
  , shoot, reload, throw, heal, stance, go, route, selectUnit, nextMerc, replan, tell, endTurn, beginCombat
  , foesLeft, mercsLeft, stepTac, botAct, bleedOut
  ) where

import Control.Monad
import Control.Monad.ST
import Control.Monad.State.Strict
import Data.Array.Base (unsafeAt, unsafeFreeze, unsafeRead, unsafeWrite)
import Data.Array.ST (STUArray, newArray)
import Data.Array.Unboxed
import Data.Foldable
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Word
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Draw.Art
import Iron.Rules.Data
import Iron.Rules.Types

-- | The side of the square tactical map.
mapN :: Int
mapN = 26

data Team = Mercs | Regime | Militia deriving (Eq, Enum, Show)

data Unit = Unit
  { uTeam :: Team
  , uMerc, uX, uY, uHp, uMaxHp, uAp, uAgi, uMrk, uMed, uLvl, uWpn, uAmmo, uGren, uKits, uArmor :: Int
  , uCrouch :: Bool
  , uDir :: Int
  , uAlive, uAlert, uSeen, uElite :: Bool
  , uXp, uKills :: Int
  , uMv, uFx, uFy :: Int -- ^ sliding between tiles: frames left and where from
  , uHurt :: Int
  }
  deriving (Eq, Show)

data Tracer = Tracer {tcXa, tcYa, tcXb, tcYb :: Float, tcT :: Int, tcHit :: Bool}

-- | A grenade in flight, or a barrel about to go up; the last field is who caused it.
data Lob = Lob {lXa, lYa, lXb, lYb, lT, lBy :: Int}

data Blast = Blast {bX, bY, bT :: Int}

-- | A word floating up from a tile.
data Float' = Float' {fltX, fltY :: Int, fltS :: String, fltCol :: Word32, fltT :: Int}

data Outcome = Fighting | Victory | Defeat | Retreated deriving (Eq, Enum, Show)

data Act = Shooting | Grenade | FirstAid deriving (Eq, Enum, Show)

data Tac = Tac
  { tRng :: Rng
  , tSnd :: Seq Sfx
  , tGround, tObj, tObjHp :: UArray Int Int
  , tVis :: UArray Int Bool
  , tReach :: UArray Int Int -- ^ movement cost from the selected unit, 9999 when out of reach
  , tPrev :: UArray Int Int
  , tUnits :: Seq Unit
  , tSel :: Int -- ^ the selected unit, or -1
  , tTurn :: Team
  , tRound :: Int
  , tCombat, tNight, tDefend :: Bool
  , tQuiet, tWait :: Int
  , tMover :: Int -- ^ the walking unit, or -1
  , tPath :: [Int] -- ^ tiles still to walk, next one first
  , tCur, tTries :: Int
  , tKnown :: Maybe (Int, Int) -- ^ the last place the regime saw a merc
  , tAim, tZone :: Int
  , tBurst :: Bool
  , tAct :: Act
  , tCamX, tCamY, tToX, tToY :: Float
  , tTracers :: Seq Tracer
  , tLobs :: Seq Lob
  , tBlasts :: Seq Blast
  , tFloats :: Seq Float'
  , tMsg :: String
  , tMsgT, tBanner :: Int
  , tDone :: Outcome
  , tDoneT :: Int
  , tLoot :: Seq Int
  }

type Battle = State Tac

newTac :: Tac
newTac =
  Tac
    { tRng = newRng 1, tSnd = Seq.empty, tGround = grid 0, tObj = grid 0, tObjHp = grid 0
    , tVis = listArray (0, mapN * mapN - 1) (repeat False), tReach = grid 9999, tPrev = grid (-1)
    , tUnits = Seq.empty, tSel = -1, tTurn = Mercs, tRound = 1, tCombat = False, tNight = False, tDefend = False
    , tQuiet = 0, tWait = 0, tMover = -1, tPath = [], tCur = 0, tTries = 0, tKnown = Nothing
    , tAim = 1, tZone = 0, tBurst = False, tAct = Shooting, tCamX = 0, tCamY = 0, tToX = 0, tToY = 0
    , tTracers = Seq.empty, tLobs = Seq.empty, tBlasts = Seq.empty, tFloats = Seq.empty, tMsg = "", tMsgT = 0
    , tBanner = 0, tDone = Fighting, tDoneT = 0, tLoot = Seq.empty
    }
  where
    grid v = listArray (0, mapN * mapN - 1) (repeat v)

-- Helpers ---------------------------------------------------------------------

cell :: Int -> Int -> Int
cell x y = y * mapN + x
{-# INLINE cell #-}

onMap :: Int -> Int -> Bool
onMap x y = x >= 0 && y >= 0 && x < mapN && y < mapN

unit :: Tac -> Int -> Unit
unit t = Seq.index (tUnits t)

unitList :: Tac -> [Unit]
unitList = toList . tUnits

indexed :: Tac -> [(Int, Unit)]
indexed t = zip [0 ..] (unitList t)

getUnit :: Int -> Battle Unit
getUnit n = gets (`unit` n)

onUnit :: Int -> (Unit -> Unit) -> Battle ()
onUnit n f = modify' $ \t -> t {tUnits = adjustS f n (tUnits t)}

draw' :: (Rng -> (a, Rng)) -> Battle a
draw' f = state $ \t -> let (v, r) = f (tRng t) in (v, t {tRng = r})

below' :: Int -> Battle Int
below' = draw' . belowR

chance' :: Int -> Battle Bool
chance' = draw' . chanceR

snd' :: Sfx -> Battle ()
snd' k = modify' $ \t -> t {tSnd = tSnd t |> k}

wait' :: Int -> Battle ()
wait' n = modify' $ \t -> t {tWait = n}

tell :: String -> Battle ()
tell s = modify' $ \t -> t {tMsg = s, tMsgT = 200}

solid, lowCover, opaque :: Int -> Bool
solid o = o /= oNone && o /= oDoor && o /= oBush && o /= oRubble
lowCover o = o == oCrate || o == oBags || o == oBarrel || o == oWindow
opaque o = o == oWall || o == oDoor || o == oRock

-- | How much damage an object takes before it falls apart.
tough :: Int -> Int
tough o = unsafeAt (utable [0, 90, 30, 30, 60, 40, 45, 160, 10, 0, 12]) o

-- | Whether somebody could stand on a tile.
free :: Tac -> Int -> Int -> Bool
free t x y = onMap x y && not (solid (tObj t ! cell x y)) && tGround t ! cell x y /= gWater && unitAt t x y == Nothing

-- | The living unit on a tile.
unitAt :: Tac -> Int -> Int -> Maybe Int
unitAt t x y = Seq.findIndexL (\u -> uAlive u && uX u == x && uY u == y) (tUnits t)

hostile :: Team -> Team -> Bool
hostile a b = (a == Regime) /= (b == Regime)

-- Terrain ---------------------------------------------------------------------

putObj :: Int -> Int -> Int -> Battle ()
putObj x y o = when (onMap x y) $ modify' $ \t -> t {tObj = tObj t // [(cell x y, o)], tObjHp = tObjHp t // [(cell x y, tough o)]}

setGround :: Int -> Int -> Int -> Battle ()
setGround x y g = modify' $ \t -> t {tGround = tGround t // [(cell x y, g)]}

house :: Int -> Int -> Int -> Int -> Int -> Battle ()
house x y w h floorKind = do
  -- dry land and a clear path all round
  forM_ [y - 1 .. y + h] $ \j -> forM_ [x - 1 .. x + w] $ \i -> when (onMap i j) $ do
    t <- get
    when (tGround t ! cell i j == gWater) $ setGround i j gDirt
    when (solid (tObj t ! cell i j)) $ putObj i j oNone
  forM_ [y .. y + h - 1] $ \j -> forM_ [x .. x + w - 1] $ \i -> when (onMap i j) $ do
    let sideX = i == x || i == x + w - 1
        sideY = j == y || j == y + h - 1
    setGround i j floorKind
    o <-
      if sideX || sideY
        then
          if sideX && sideY
            then pure oWall
            else (\w' -> if w' then oWindow else oWall) <$> chance' 28
        else (\b -> if b then oCrate else oNone) <$> chance' 10
    putObj i j o
  let mx = x + w `quot` 2
      my = y + h `quot` 2
  putObj mx (y + h - 1) oDoor
  putObj (x + w - 1) my oDoor
  back <- chance' 60
  when back $ putObj mx y oDoor
  side <- chance' 60
  when side $ putObj x my oDoor
  -- doorways stay clear on both sides
  putObj mx (y + h - 2) oNone
  putObj (x + w - 2) my oNone
  putObj mx (y + 1) oNone
  putObj (x + 1) my oNone

-- | Builds terrain for a kind of sector; the same seed always gives the same place.
buildTac :: Char -> Word32 -> Battle ()
buildTac kind seed = do
  modify' $ \t -> t {tRng = newRng seed}
  forM_ tiles $ \(x, y) -> do
    let q = noise (i2f x / 5) (i2f y / 5) 0 seed
        g
          | kind `elem` "jHf" && q < 0.17 = gWater
          | q > 0.66 = gDirt
          | kind == 'd' || kind == 'm' = gSand
          | otherwise = gGrass
    setGround x y g
    putObj x y oNone
    when (g /= gWater) $ do
      roll <- below' 100
      let o
            | roll < trees = oTree
            | roll < trees + rocks = oRock
            | roll < trees + rocks + bushes = oBush
            | roll == 99 = oCrate
            | otherwise = oNone
      when (o /= oNone) $ putObj x y o
  when (kind `elem` "atC") $
    -- a road or runway across the middle
    forM_ [0 .. mapN - 1] $ \y -> forM_ [11 .. 14] $ \x -> setGround x y gRoad >> putObj x y oNone
  case kind of
    't' -> forM_ [(2, 3), (17, 3), (4, 10), (19, 10), (3, 18), (17, 18)] $ \(x, y) -> house x y 6 6 gFloor
    'C' -> do
      house 6 6 14 12 gFloor
      forM_ [9 .. 14] $ \y -> putObj 10 y (if y == 11 || y == 12 then oDoor else oWall)
      forM_ [9 .. 14] $ \y -> putObj 15 y (if y == 12 || y == 13 then oDoor else oWall)
      forM_ [3 .. 22] $ \x -> when (x `rem` 5 /= 0) $ putObj x 3 oBags >> putObj x 21 oBags
    'a' -> do
      house 3 4 7 7 gMetal
      house 17 13 7 8 gMetal
      forM_ [0 .. 3] $ \k -> putObj (17 + k) 7 oBarrel
    's' -> do
      house 10 10 7 6 gMetal
      forM_ [0 .. 11] $ \k -> when (k `rem` 4 /= 1) $ do
        putObj (7 + k) 7 oBags
        putObj (7 + k) 18 oBags
        putObj 6 (8 + k * 9 `quot` 12) oBags
        putObj 20 (8 + k * 9 `quot` 12) oBags
      forM_ [0 .. 2] $ \k -> putObj 18 (9 + k * 2) oBarrel
    'm' -> do
      house 4 14 7 6 gMetal
      house 15 5 6 6 gFloor
      forM_ [0 .. 4] $ \k -> putObj (13 + k) 16 (if even k then oCrate else oBarrel)
    'j' -> house 10 10 5 5 gFloor
    _
      | kind == 'f' || kind == 'H' -> house 4 5 6 6 gFloor >> house 15 14 7 6 gFloor
      | otherwise -> house 9 9 6 5 gFloor
  replicateM_ 7 $ do
    x <- (4 +) <$> below' 16
    y <- (4 +) <$> below' 17
    forM_ [x .. x + 2] $ \i -> do
      t <- get
      let g = tGround t ! cell i y
      when (tObj t ! cell i y == oNone && g /= gFloor && g /= gWater) $ putObj i y oBags
  where
    tiles = [(x, y) | y <- [0 .. mapN - 1], x <- [0 .. mapN - 1]]
    pick def xs = maybe def id (lookup kind xs) :: Int
    trees = pick 3 [('j', 15), ('f', 5), ('H', 5), ('t', 4), ('d', 1), ('m', 1)]
    rocks = pick 1 [('d', 6), ('m', 7)]
    bushes = pick 4 [('j', 9), ('d', 2), ('m', 1)]

-- Movement maps ---------------------------------------------------------------

stepCost :: Bool -> Int -> Bool -> Int
stepCost diag o slow = (if diag then 3 else 2) + (if o == oBush || o == oRubble then 1 else 0) + (if slow then 1 else 0)

-- | Spreads outward from a tile and fills 'tReach' and 'tPrev'. Units block unless @ghost@.
flood :: Int -> Int -> Bool -> Bool -> Battle ()
flood x0 y0 ghost slow = modify' $ \t ->
  let (reach, prev) = spread t in t {tReach = reach, tPrev = prev}
  where
    spread t = runST $ do
      reach <- newArray (0, mapN * mapN - 1) 9999 :: ST s (STUArray s Int Int)
      prev <- newArray (0, mapN * mapN - 1) (-1) :: ST s (STUArray s Int Int)
      let taken :: UArray Int Bool
          taken = accumArray (\_ b -> b) False (0, mapN * mapN - 1) $
            [ (cell (uX u) (uY u), True)
            | not ghost
            , u <- unitList t
            , uAlive u && (uTeam u /= Regime || uSeen u || tTurn t /= Mercs)
            ]
          blocked k = solid (unsafeAt (tObj t) k)
          visit c = do
            d <- unsafeRead reach c
            let (cy, cx) = c `quotRem` mapN
                try k = do
                  let !nx = cx + unsafeAt dirX k
                      !ny = cy + unsafeAt dirY k
                      !m = cell nx ny
                  if onMap nx ny && not (blocked m) && unsafeAt (tGround t) m /= gWater && not (unsafeAt taken m)
                    && (even k || (not (blocked (cell cx ny)) && not (blocked (cell nx cy))))
                    then do
                      let !w = d + stepCost (odd k) (unsafeAt (tObj t) m) slow
                      old <- unsafeRead reach m
                      if w < old
                        then unsafeWrite reach m w >> unsafeWrite prev m c >> pure True
                        else pure False
                    else pure False
            ks <- filterM try [0 .. 7]
            pure [cell (cx + unsafeAt dirX k) (cy + unsafeAt dirY k) | k <- ks]
          -- a queue as a front list and a reversed back list
          run [] [] = pure ()
          run [] back = run (reverse back) []
          run (c : front) back = do
            new <- visit c
            run front (foldl' (flip (:)) back new)
      unsafeWrite reach (cell x0 y0) 0
      run [cell x0 y0] []
      r <- unsafeFreeze reach
      p <- unsafeFreeze prev
      pure (r :: UArray Int Int, p :: UArray Int Int)

-- | The route found by the last flood, first step first.
route :: Tac -> Int -> Int -> [Int]
route t x y
  | tReach t ! cell x y >= 9999 = []
  | otherwise = back (cell x y) []
  where
    back c acc = let p = tPrev t ! c in if p >= 0 then back p (c : acc) else acc

-- Sight and odds --------------------------------------------------------------

-- | Nothing when the line is blocked, otherwise the accuracy lost to foliage on the way.
los :: Tac -> Int -> Int -> Int -> Int -> Maybe Int
los t xa ya xb yb = go 1 0 (-1)
  where
    !n = max (abs (xb - xa)) (abs (yb - ya)) * 2
    go :: Int -> Int -> Int -> Maybe Int
    go !i !pen !lastK
      | i >= n = if pen > 60 then Nothing else Just pen
      | otherwise =
          -- round half up in both directions so that sight is mutual
          let !x = (xa * n * 2 + (xb - xa) * i * 2 + n) `quot` (2 * n)
              !y = (ya * n * 2 + (yb - ya) * i * 2 + n) `quot` (2 * n)
              !k = cell x y
              !o = unsafeAt (tObj t) k
           in if k == lastK || (x == xa && y == ya) || (x == xb && y == yb)
                then go (i + 1) pen lastK
                else
                  if opaque o
                    then Nothing
                    else go (i + 1) (pen + (if o == oTree then 22 else if o == oBush then 6 else 0)) k

dist :: Int -> Int -> Int -> Int -> Int
dist xa ya xb yb = max dx dy + min dx dy * 2 `quot` 5
  where
    !dx = abs (xa - xb)
    !dy = abs (ya - yb)

apart :: Unit -> Unit -> Int
apart a b = dist (uX a) (uY a) (uX b) (uY b)

lineTo :: Tac -> Unit -> Unit -> Maybe Int
lineTo t a b = los t (uX a) (uY a) (uX b) (uY b)

-- | From how far away a unit can be noticed.
sight :: Tac -> Unit -> Int
sight t u = max (base - (if uCrouch u then 2 else 0) - hidden) 2
  where
    base = if tNight t then 9 else 15
    hidden
      | tObj t ! cell (uX u) (uY u) /= oBush = 0
      | uCrouch u = 6
      | otherwise = 3

sees :: Tac -> Unit -> Unit -> Bool
sees t a b = apart a b <= sight t b && lineTo t a b /= Nothing

-- | Protection from low objects beside a target, on the shooter's side:
-- shooter's tile, target's tile, whether the target crouches.
cover :: Tac -> (Int, Int) -> (Int, Int) -> Bool -> Int
cover t (sx, sy) (x, y) crouch
  | dist sx sy x y <= 1 = 0
  | dx /= 0 && dy /= 0 = maximum (straight : [if crouch then 28 else 14 | p <- [obj (x + dx) y, obj x (y + dy)], lowCover p || solid p])
  | otherwise = straight
  where
    dx = if abs (sy - y) > abs (sx - x) * 2 then 0 else sgn (sx - x)
    dy = if abs (sx - x) > abs (sy - y) * 2 then 0 else sgn (sy - y)
    obj i j = if onMap i j then tObj t ! cell i j else 0
    o = obj (x + dx) (y + dy)
    straight
      | o == oTree || o == oRock || o == oWall = 26
      | lowCover o = if crouch then 42 else 22
      | otherwise = 0

-- | Percent chance that one round finds its mark: aim 0..3, zone (0 body, 1 head, 2 legs), burst.
chance :: Tac -> Unit -> Unit -> Int -> Int -> Bool -> Int
chance t a b aim zone burst = case lineTo t a b of
  Nothing -> 0
  Just block ->
    iclamp
      ( uMrk a * 8 `quot` 10 + uLvl a * 2 + wAcc w + aim * 9 + 8
          - (if d > near then (d - near) * 44 `quot` max near 1 else 0)
          - (if wRange w > 20 && d < 5 then 24 else 0)
          + (if d <= 2 then 14 else 0)
          - block
          - cover t (uX a, uY a) (uX b, uY b) (uCrouch b)
          - (if uCrouch b then 7 else 0)
          + (if uCrouch a then 7 else 0)
          - (if tNight t then max 0 (d - 5) * 2 else 0)
          - (case zone of 1 -> 22; 2 -> 4; _ -> 0)
          - (if burst then 13 else 0)
          - (if uHp a * 2 < uMaxHp a then 8 else 0)
      )
      2
      96
  where
    w = weapon (uWpn a)
    d = apart a b
    near = wRange w `quot` 2

shotAp :: Unit -> Int -> Bool -> Int
shotAp u aim burst = wAp (weapon (uWpn u)) + aim * 2 + if burst then 3 else 0

maxAp :: Unit -> Int
maxAp u = max (14 + uAgi u `quot` 8 + uLvl u - if uHp u * 2 < uMaxHp u then 4 else 0) 8

-- | The facing nearest to a direction.
face :: Int -> Int -> Int
face dx dy = head ([k | k <- [0 .. 7], dirX ! k == sx, dirY ! k == sy] ++ [0])
  where
    sx = if abs dx * 2 < abs dy then 0 else sgn dx
    sy = if abs dy * 2 < abs dx then 0 else sgn dy

pop :: Int -> Int -> String -> Word32 -> Battle ()
pop x y s col = modify' $ \t ->
  let off = negate 9 * length (filter (\f -> fltX f == x && fltY f == y) (toList (tFloats t)))
   in t {tFloats = tFloats t |> Float' x y s col off}

-- | Recomputes what the player's side can see. Returns how many foes came into view.
look :: Battle Int
look = do
  t <- get
  let r = if tNight t then 9 else 15
      ours = [u | u <- unitList t, uAlive u, uTeam u /= Regime]
      vis = runVis $ \mark seen -> forM_ ours $ \u ->
        forM_ [max 0 (uY u - r) .. min mapN (uY u + r + 1) - 1] $ \y ->
          forM_ [max 0 (uX u - r) .. min mapN (uX u + r + 1) - 1] $ \x -> do
            already <- seen (cell x y)
            when (not already && dist (uX u) (uY u) x y <= r && los t (uX u) (uY u) x y /= Nothing) $ mark (cell x y)
      spotted u
        | uAlive u && uTeam u == Regime = u {uSeen = any (\o -> sees t o u) ours}
        | otherwise = u
      units = mapS spotted (tUnits t)
      fresh = length [() | (a, b) <- zip (unitList t) (toList units), uAlive a, uTeam a == Regime, uSeen b, not (uSeen a)]
  put t {tVis = vis, tUnits = units}
  pure fresh

runVis :: (forall s. (Int -> ST s ()) -> (Int -> ST s Bool) -> ST s ()) -> UArray Int Bool
runVis f = runST $ do
  a <- newArray (0, mapN * mapN - 1) False :: ST s (STUArray s Int Bool)
  f (\k -> unsafeWrite a k True) (unsafeRead a)
  unsafeFreeze a

-- | Regime soldiers who can see one of ours raise the alarm.
spot :: Battle Bool
spot = do
  t <- get
  let ours = [u | u <- unitList t, uAlive u, uTeam u /= Regime]
      sightings = [(n, [u | u <- ours, sees t e u]) | (n, e) <- indexed t, uAlive e, uTeam e == Regime]
      witnesses = [n | (n, _ : _) <- sightings]
  case concatMap snd sightings of
    [] -> pure False
    seen -> do
      let u = last seen
          at' = (uX u, uY u)
          rouse n e
            | uAlive e && uTeam e == Regime && (n `elem` witnesses || dist (uX e) (uY e) (fst at') (snd at') < 16) = e {uAlert = True}
            | otherwise = e
      put t {tKnown = Just at', tUnits = Seq.mapWithIndex rouse (tUnits t)}
      pure True

noiseAt :: Int -> Int -> Int -> Battle ()
noiseAt x y r = modify' $ \t ->
  let hears u = uTeam u == Regime && uAlive u && dist (uX u) (uY u) x y <= r
      known = case tKnown t of
        Nothing | any hears (tUnits t) -> Just (x, y)
        k -> k
   in t {tUnits = mapS (\u -> if hears u then u {uAlert = True} else u) (tUnits t), tKnown = known}

beginCombat :: Battle ()
beginCombat = do
  already <- gets tCombat
  unless already $ do
    modify' $ \t ->
      t {tCombat = True, tQuiet = 0, tPath = [], tMover = -1, tTurn = Mercs, tRound = 1, tUnits = mapS (\u -> u {uAp = maxAp u}) (tUnits t), tBanner = 70}
    snd' SfxAlarm
    tell "Contact! You have the initiative."
    replan
    -- frame both sides
    t <- get
    when (tSel t >= 0) $ do
      let a = unit t (tSel t)
          foes = [(apart a u, u) | u <- unitList t, uAlive u, uSeen u, uTeam u == Regime]
          closest (near, best) (d, u) = if d < near then (d, Just u) else (near, best)
      forM_ (snd (foldl' closest (99, Nothing) foes)) $ \u ->
        put t {tToX = i2f ((uX a - uY a + uX u - uY u) * 8), tToY = i2f ((uX a + uY a + uX u + uY u) * 4)}

-- | Refreshes the movement map of the selected unit.
replan :: Battle ()
replan = do
  t <- get
  when (tSel t < 0 || not (uAlive (unit t (tSel t)))) nextMerc
  sel <- gets tSel
  when (sel >= 0) $ do
    u <- getUnit sel
    flood (uX u) (uY u) False (uCrouch u)

nextMerc :: Battle ()
nextMerc = do
  t <- get
  let n = Seq.length (tUnits t)
      order = [(max (tSel t) 0 + k) `rem` n | k <- [1 .. n]]
  case [i | i <- order, let u = unit t i, uAlive u, uTeam u == Mercs] of
    i : _ -> selectUnit i
    [] -> put t {tSel = -1}

selectUnit :: Int -> Battle ()
selectUnit i = do
  u <- getUnit i
  modify' $ \t -> t {tSel = i, tAct = Shooting, tBurst = tBurst t && wBurst (weapon (uWpn u)) > 0}
  focus (uX u) (uY u)
  flood (uX u) (uY u) False (uCrouch u)

focus :: Int -> Int -> Battle ()
focus x y = modify' $ \t -> t {tToX = i2f ((x - y) * 16), tToY = i2f ((x + y) * 8)}

-- Deployment ------------------------------------------------------------------

-- | Places both sides: squad, foes, militia, hardness, the edge attackers arrive from
-- (0 west, 1 east, 2 north, 3 south), whether we defend, and whether it is night.
deploy :: [Unit] -> Int -> Int -> Int -> Int -> Bool -> Bool -> Battle ()
deploy squad foes militia hard side defend night = do
  modify' $ \t ->
    newTac {tRng = tRng t, tSnd = tSnd t, tGround = tGround t, tObj = tObj t, tObjHp = tObjHp t, tNight = night, tDefend = defend}
  -- the connected ground everyone must stand on
  let starts = [(13, 13), (2, 2), (23, 2), (2, 23), (23, 23), (2, 13), (23, 13), (13, 2), (13, 23)]
      connected = map (< 9999) . elems <$> gets tReach
  sizes <- forM starts $ \(x, y) -> do
    ok <- gets (\t -> free t x y)
    if ok
      then flood x y True False >> (\r -> (length (filter id r), (x, y))) <$> connected
      else pure (0, (x, y))
  let (_, (bx, by)) = foldl' (\b s -> if fst s > fst b then s else b) (0, (13, 13)) sizes
  flood bx by True False
  ok <- listArray (0, mapN * mapN - 1) <$> connected
  let join u = modify' $ \t -> t {tUnits = tUnits t |> u}
      sideDir = [4, 0, 6, 2] !! side
  forM_ squad $ \s -> do
    u <- place ok defend side s
    join u {uDir = if defend then sideDir else (sideDir + 4) `rem` 8}
  forM_ [0 .. min militia 6 - 1] $ \i -> do
    mrk <- (52 +) <$> below' 15
    soldier Militia mrk 1 (if i `rem` 3 == 0 then 4 else 2) 0 >>= place ok defend side >>= join
  forM_ [0 .. foes - 1] $ \i -> do
    elite <- chance' (max (hard * 5 - 12) 0)
    let plus n = if elite then n else 0
    w <- below' (iclamp (1 + hard `quot` 2) 1 6 + 1)
    mrk <- below' 14
    s <- soldier Regime (42 + hard * 2 + mrk + plus 14) (1 + hard `quot` 3 + plus 2) (min (w + plus 2) 7) (if elite then 2 else if hard > 5 then 1 else 0)
    gren <- chance' (10 + hard * 4)
    u <- place ok (not defend) side s
    d <- below' 8
    low <- if i == 0 && not defend then chance' 50 else pure False
    join u {uElite = elite, uGren = if gren then 1 else 0, uDir = d, uAlert = defend, uCrouch = low}
  modify' $ \t -> t {tUnits = mapS (\u -> u {uAp = maxAp u}) (tUnits t)}
  nextMerc
  modify' $ \t -> t {tCamX = tToX t, tCamY = tToY t}
  void look
  if defend
    then do
      modify' $ \t -> t {tCombat = True, tKnown = Just (13, 13), tBanner = 70}
      tell "They are coming. Hold the sector!"
    else do
      noticed <- spot
      if noticed then beginCombat else tell "No contact yet: your team moves freely."
  replan

blank :: Unit
blank =
  Unit
    { uTeam = Mercs, uMerc = -1, uX = 0, uY = 0, uHp = 1, uMaxHp = 1, uAp = 20, uAgi = 0, uMrk = 0, uMed = 0, uLvl = 1, uWpn = 0
    , uAmmo = 0, uGren = 0, uKits = 0, uArmor = 0, uCrouch = False, uDir = 0, uAlive = True, uAlert = False, uSeen = False
    , uElite = False, uXp = 0, uKills = 0, uMv = 0, uFx = 0, uFy = 0, uHurt = 0
    }

soldier :: Team -> Int -> Int -> Int -> Int -> Battle Unit
soldier team mrk lvl wpn armor = do
  hp <- (\n -> 46 + n + lvl * 4) <$> below' 18
  agi <- (\n -> 50 + n + lvl * 2) <$> below' 25
  pure blank {uTeam = team, uHp = hp, uMaxHp = hp, uAgi = agi, uMrk = mrk, uLvl = lvl, uWpn = wpn, uAmmo = wMag (weapon wpn), uArmor = armor}

-- | A merc as a tactical unit.
enlist :: Int -> Merc -> Unit
enlist i m =
  blank
    { uMerc = i, uHp = mHp m, uMaxHp = mMaxHp m, uAgi = mAgi m, uMrk = mMrk m, uMed = mMed m, uLvl = mLvl m, uWpn = mWpn m
    , uAmmo = wMag (weapon (mWpn m)), uGren = mGren m, uKits = mKits m, uArmor = mArmor m, uAlert = True, uSeen = True
    }

-- | Finds a standing spot: near the middle, or on an edge strip.
place :: UArray Int Bool -> Bool -> Int -> Unit -> Battle Unit
place ok middle side u = go 0
  where
    go n
      | n >= (600 :: Int) = do
          t <- get
          pure $ case [(x, y) | y <- [0 .. mapN - 1], x <- [0 .. mapN - 1], ok ! cell x y, free t x y] of
            (x, y) : _ -> u {uX = x, uY = y}
            [] -> u
      | otherwise = do
          x <- below' mapN
          y <- below' mapN
          t <- get
          let deep = n `quot` 40
              edge = [x, mapN - 1 - x, y, mapN - 1 - y] !! side
              along = if side < 2 then y else x
              fits
                -- keep defenders away from the attackers' edge
                | middle = edge > 11 - deep `quot` 3 && x > 1 && y > 1 && x < mapN - 2 && y < mapN - 2
                | otherwise = edge < 3 + deep && abs (along - 13) < 5 + deep
          if fits && ok ! cell x y && free t x y then pure u {uX = x, uY = y} else go (n + 1)

-- Damage ----------------------------------------------------------------------

-- | Damage below zero that nobody survives.
bleedOut :: Int
bleedOut = -20

kill :: Int -> Int -> Battle ()
kill v by = do
  u <- getUnit v
  -- a merc who is only just down can be carried out if the battle is won
  let ours = uTeam u == Mercs
      isDown = ours && uHp u > bleedOut
  onUnit v $ \w -> w {uAlive = False, uMv = 0, uHp = if isDown then uHp w else if ours then bleedOut else 0}
  pop (uX u) (uY u) (if isDown then "DOWN" else "KILLED") 0xff4030
  when (by >= 0) $ onUnit by $ \w -> w {uKills = uKills w + 1, uXp = uXp w + 22 + uLvl u * 5}
  when (uTeam u == Regime) $ do
    dropped <- chance' 34
    when dropped $ modify' $ \t -> t {tLoot = tLoot t |> uWpn u}
  when ours $ tell (nick (uMerc u) ++ if isDown then " is down! Win the battle to save them." else " is dead.")
  modify' $ \t -> if tMover t == v then t {tPath = [], tMover = -1} else t

wound :: Int -> Int -> Int -> Battle ()
wound v dmg by = do
  u <- getUnit v
  when (uAlive u) $ do
    onUnit v $ \w -> w {uHp = uHp w - dmg, uHurt = 12, uAlert = True}
    pop (uX u) (uY u) ('-' : show dmg) 0xff8060
    snd' SfxHurt
    when (uHp u - dmg <= 0) $ kill v by

-- | Damages the object on a tile.
chip :: Int -> Int -> Int -> Int -> Battle ()
chip x y dmg by = when (onMap x y) $ do
  t <- get
  let k = cell x y
      o = tObj t ! k
      hp = tObjHp t ! k - dmg
  unless (o == oNone || o == oRubble) $ do
    put t {tObjHp = tObjHp t // [(k, hp)], tObj = if hp <= 0 then tObj t // [(k, if o == oBush then oNone else oRubble)] else tObj t}
    when (hp <= 0 && o == oBarrel) $ modify' $ \s -> s {tLobs = tLobs s |> Lob x y x y 3 by}

-- | Fires at a unit: shooter, target, aim, zone, burst, and whether it interrupts.
-- Returns False if the shot is not possible.
shoot :: Int -> Int -> Int -> Int -> Bool -> Bool -> Battle Bool
shoot a b aim zone auto react = do
  t <- get
  let s = unit t a
      v = unit t b
      w = weapon (uWpn s)
      burst = auto && wBurst w > 0
      cost = shotAp s aim burst
      pct = chance t s v aim zone burst
      n = if burst then min (wBurst w) (uAmmo s) else 1
      range' = apart s v
  if uAp s < cost || uAmmo s <= 0 || not (uAlive v) || lineTo t s v == Nothing
    then pure False
    else do
      onUnit a $ \u -> u {uAp = uAp u - cost, uDir = face (uX v - uX s) (uY v - uY s), uAmmo = uAmmo u - n}
      hits <- fmap (length . filter id) $ forM [0 .. n - 1] $ \i -> do
        ok <- chance' (max (pct - i * 3) 2)
        (tx, ty) <-
          if ok
            then pure (i2f (uX v), i2f (uY v))
            else do
              over <- (\u -> 1 + u * 2) <$> draw' unitR
              let d = max (i2f range') 1
              ex <- draw' (spreadR 1.2)
              ey <- draw' (spreadR 1.2)
              pure (i2f (uX v) + (i2f (uX v - uX s) / d * over + ex), i2f (uY v) + (i2f (uY v - uY s) / d * over + ey))
        modify' $ \q -> q {tTracers = tTracers q |> Tracer (i2f (uX s)) (i2f (uY s)) tx ty (0 - i * 4) ok}
        standing <- uAlive <$> getUnit b
        if ok && standing
          then do
            roll <- below' 61
            let base = wDmg w * (70 + roll) `quot` 100
                zoned = case zone of
                  1 -> base * 19 `quot` 10
                  2 -> base * 7 `quot` 10
                  _ -> base
                -- pellets spread out
                spent = if uWpn s == 3 then zoned - range' * 4 else zoned
            when (zone == 2) $ onUnit b $ \u -> u {uAp = max (uAp u - 6) 0}
            wound b (max (spent - uArmor v * 6) 3) a
            pure True
          else do
            unless ok $ do
              -- strays chew up whatever stands around the target
              near <- chance' 45
              if near
                then chip (uX v + sgn (uX s - uX v)) (uY v + sgn (uY s - uY v)) (wDmg w) a
                else chip (roundI tx) (roundI ty) (wDmg w) a
            pure False
      onUnit a $ \u -> u {uXp = uXp u + 2 + hits * 4}
      when (hits == 0) $ pop (uX v) (uY v) "MISS" 0xc0c8d0
      when react $ pop (uX s) (uY s) "INTERRUPT" 0xffe060
      snd' SfxRifle
      when (n > 1) $ snd' SfxRifle
      wait' (24 + n * 4)
      noiseAt (uX s) (uY s) 18
      beginCombat
      void look
      pure True

reload :: Int -> Battle Bool
reload a = do
  t <- get
  let u = unit t a
      m = wMag (weapon (uWpn u))
  if uAmmo u >= m || (tCombat t && uAp u < 6)
    then pure False
    else do
      onUnit a $ \v -> v {uAmmo = m, uAp = if tCombat t then uAp v - 6 else uAp v}
      snd' SfxReload
      pop (uX u) (uY u) "RELOAD" 0xa0d0ff
      wait' 10
      pure True

grenadeAp, grenadeRange, healAp :: Int
grenadeAp = 9
grenadeRange = 9
healAp = 10

throw :: Int -> Int -> Int -> Battle Bool
throw a x y = do
  t <- get
  let u = unit t a
  if uGren u <= 0 || uAp u < grenadeAp || not (onMap x y) || dist (uX u) (uY u) x y > grenadeRange || los t (uX u) (uY u) x y == Nothing
    then pure False
    else do
      onUnit a $ \v -> v {uGren = uGren v - 1, uAp = uAp v - grenadeAp, uDir = face (x - uX u) (y - uY u)}
      true <- chance' (55 + uMrk u `quot` 3)
      let astray v = (\d -> iclamp (v + d) 0 (mapN - 1)) <$> draw' (rangeR (-1) 1)
      (bx, by) <- if true then pure (x, y) else (,) <$> astray x <*> astray y
      modify' $ \s -> s {tLobs = tLobs s |> Lob (uX u) (uY u) bx by 26 a}
      snd' SfxStep
      wait' 60
      beginCombat
      pure True

explode :: Lob -> Battle ()
explode l = do
  let (x0, y0) = (lXb l, lYb l)
  modify' $ \t -> t {tBlasts = tBlasts t |> Blast x0 y0 0}
  snd' SfxBigBoom
  noiseAt x0 y0 20
  forM_ [y0 - 2 .. y0 + 2] $ \y -> forM_ [x0 - 2 .. x0 + 2] $ \x -> do
    let d = dist x y x0 y0
    when (onMap x y && d <= 2) $ chip x y (95 - d * 35) (lBy l)
  count' <- gets (Seq.length . tUnits)
  forM_ [0 .. count' - 1] $ \n -> do
    u <- getUnit n
    let d = dist (uX u) (uY u) x0 y0
    when (uAlive u && d <= 2) $ do
      roll <- draw' (rangeR (-6) 6)
      wound n (max (52 - d * 15 + roll - uArmor u * 6) 4) (lBy l)
  modify' $ \t -> t {tWait = max (tWait t) 26}
  void look
  replan

heal :: Int -> Int -> Battle Bool
heal a b = do
  t <- get
  let u = unit t a
      v = unit t b
      n = min (12 + uMed u `quot` 3) (uMaxHp v - uHp v)
      spent = if tCombat t then healAp else 0
  if uKits u <= 0 || uAp u < spent || not (uAlive v) || hostile (uTeam u) (uTeam v) || uHp v >= uMaxHp v || apart u v > 1
    then pure False
    else do
      onUnit a $ \w -> w {uAp = uAp w - spent, uKits = uKits w - 1, uXp = uXp w + 8}
      onUnit b $ \w -> w {uHp = uHp w + n}
      pop (uX v) (uY v) ('+' : show n) 0x80ff90
      snd' SfxPower
      wait' 16
      pure True

-- | Crouches or stands up.
stance :: Int -> Battle ()
stance a = do
  t <- get
  let spent = if tCombat t then 2 else 0
  when (uAp (unit t a) >= spent) $ do
    onUnit a $ \u -> u {uAp = uAp u - spent, uCrouch = not (uCrouch u)}
    snd' SfxStep
    void look
    replan

-- Walking ---------------------------------------------------------------------

-- | Orders the selected unit to a tile.
go :: Int -> Int -> Battle Bool
go x y = do
  t <- get
  let c = tReach t ! cell x y
  if tSel t < 0 || c == 0 || c >= 9999 || (tCombat t && c > uAp (unit t (tSel t)))
    then pure False
    else True <$ put t {tPath = route t x y, tMover = tSel t}

-- | Anyone with action points left may fire on an enemy crossing their view.
interrupts :: Int -> Battle ()
interrupts v = do
  fighting <- gets tCombat
  n <- gets (Seq.length . tUnits)
  when fighting $ try 0 n
  where
    try i n = when (i < n) $ do
      t <- get
      let o = unit t i
          u = unit t v
          able =
            uAlive o && hostile (uTeam o) (uTeam u) && uAmmo o > 0 && uAp o >= shotAp o 0 False && sees t o u
              && apart o u <= wRange (weapon (uWpn o))
              && chance t o u 0 0 False >= 25
      when (uAlive u) $ do
        quick <- if able then chance' (16 + uLvl o * 5) else pure False
        if quick then void (shoot i v 0 0 False True) else try (i + 1) n

-- | Takes the next step of the walking unit's path.
advance :: Battle ()
advance = do
  t <- get
  let m = tMover t
      c = head (tPath t)
      rest = tail (tPath t)
      (y, x) = c `quotRem` mapN
      u = unit t m
      cost = stepCost (x /= uX u && y /= uY u) (tObj t ! c) (uCrouch u)
      frames = if uTeam u == Regime && not (uSeen u) then 1 else 8
      stop = modify' $ \s -> s {tPath = [], tMover = -1}
  if not (free t x y) || (tCombat t && uAp u < cost)
    then stop >> replan
    else do
      put t {tPath = rest, tWait = frames}
      onUnit m $ \w ->
        w {uDir = face (x - uX w) (y - uY w), uFx = uX w, uFy = uY w, uX = x, uY = y, uMv = frames, uAp = if tCombat t then uAp w - cost else uAp w}
      when (frames > 1) $ snd' SfxStep
      when (uTeam u /= Regime || uSeen u) $ focus x y
      fresh <- look
      saw <- spot
      if not (tCombat t) && (fresh > 0 || saw)
        then beginCombat
        else do
          when (fresh > 0 && uTeam u == Mercs) $ do
            -- stop and let the player think again
            modify' $ \s -> s {tPath = []}
            tell "New hostile in sight."
          interrupts m
          s <- get
          when (null (tPath s) || not (uAlive (unit s m))) $ do
            stop
            when (tTurn s == Mercs) replan

-- Turns -----------------------------------------------------------------------

countTeam :: Team -> Tac -> Int
countTeam k t = length (filter (\u -> uAlive u && uTeam u == k) (unitList t))

foesLeft, mercsLeft :: Tac -> Int
foesLeft = countTeam Regime
mercsLeft = countTeam Mercs

endTurn :: Battle ()
endTurn = do
  t <- get
  when (tTurn t == Mercs && tDone t == Fighting && tMover t < 0 && tWait t <= 0 && tCombat t) $ do
    put t {tAct = Shooting, tTurn = Militia, tCur = 0, tTries = 0}
    refresh Militia

-- | New action points for a side; a few saved ones carry over.
refresh :: Team -> Battle ()
refresh k = modify' $ \t -> t {tUnits = mapS (\u -> if uTeam u == k && uAlive u then u {uAp = maxAp u + min (uAp u) 4} else u) (tUnits t)}

nextSide :: Battle ()
nextSide = do
  modify' $ \t -> t {tCur = 0, tTries = 0}
  turn <- gets tTurn
  if turn == Militia
    then modify' (\t -> t {tTurn = Regime}) >> refresh Regime
    else do
      modify' $ \t -> t {tTurn = Mercs, tRound = tRound t + 1}
      refresh Mercs
      modify' $ \t -> t {tBanner = 50}
      void look
      noticed <- spot
      t <- get
      let live = noticed || any (\u -> uAlive u && uTeam u == Regime && uSeen u) (tUnits t)
          quiet = if live then 0 else tQuiet t + 1
      put t {tQuiet = quiet}
      when (quiet >= 3 && not (tDefend t)) $ do
        modify' $ \s -> s {tCombat = False, tKnown = Nothing, tUnits = mapS (\u -> if uTeam u == Regime then u {uAlert = False} else u) (tUnits s)}
        tell "The trail is cold. Your team moves freely again."
      when (tSel t >= 0) $ do
        u <- getUnit (tSel t)
        when (uAlive u) $ focus (uX u) (uY u)
      replan

-- | The best visible target for a unit.
target :: Tac -> Int -> Maybe Int
target t a = snd (foldl' pick (-1, Nothing) (indexed t))
  where
    u = unit t a
    pick (top, best) (n, v)
      | uAlive v && hostile (uTeam u) (uTeam v) && sees t u v && q > top = (q, Just n)
      | otherwise = (top, best)
      where
        q = chance t u v 0 0 False * 2 + (100 - uHp v) `quot` 2 + 30 - apart u v

-- | One decision of a computer-run unit. Returns False when it is finished.
think :: Int -> Battle Bool
think a = do
  t <- get
  let u = unit t a
  if uAmmo u <= 0
    then reload a
    else case target t a of
      Just b -> engage a b
      Nothing
        | not (uAlert u) && uTeam u == Regime -> patrol u
        | tTries t >= 2 -> pure False
        | otherwise -> do
            modify' $ \s -> s {tTries = tTries s + 1}
            case tKnown t of
              -- militia hold their ground unless the enemy is close by
              Just (gx, gy) | uTeam u /= Militia -> do
                (x, y) <- if dist (uX u) (uY u) gx gy <= 2 then (,) <$> below' mapN <*> below' mapN else pure (gx, gy)
                send a x y (uAp u * 2 `quot` 3)
              _ -> pure False
  where
    -- sentries stretch their legs
    patrol u = do
      tries <- gets tTries
      strolls <- if tries == 0 then chance' 25 else pure False
      if not strolls
        then pure False
        else do
          modify' $ \s -> s {tTries = 9}
          x <- (\d -> iclamp (uX u + d) 0 (mapN - 1)) <$> draw' (rangeR (-2) 2)
          y <- (\d -> iclamp (uY u + d) 0 (mapN - 1)) <$> draw' (rangeR (-2) 2)
          ok <- gets (\t -> free t x y)
          if ok then send a x y 6 else pure False

-- | Tries each option in turn until one of them acts.
firstOf :: [Battle Bool] -> Battle Bool
firstOf [] = pure False
firstOf (m : ms) = m >>= \done -> if done then pure True else firstOf ms

-- | What a computer-run unit does about a target it can see.
engage :: Int -> Int -> Battle Bool
engage a b = do
  t <- get
  let u = unit t a
      e = unit t b
      w = weapon (uWpn u)
      d = apart u e
      near = sum [if hostile (uTeam o) (uTeam u) then 1 else -3 | o <- unitList t, uAlive o, apart o e <= 2] :: Int
      dugIn = cover t (uX u, uY u) (uX e, uY e) (uCrouch e) > 20
      wantsGrenade = uGren u > 0 && uAp u >= grenadeAp && d > 3 && d <= grenadeRange && (near >= 2 || dugIn) && near > 0
      c = chance t u e 0 0 False
      cost = shotAp u 0 False
      exposed = c < 42 || cover t (uX e, uY e) (uX u, uY u) True == 0
      attack = do
        steady <-
          if wBurst w > 0 && c > 38 && uAmmo u >= wBurst w && uAp u >= cost + 3
            then chance' 55
            else pure False
        headshot <- if c > 80 then chance' 40 else pure False
        let aim = if steady || (uAp u >= cost * 2 && c > 45) then 0 else iclamp ((uAp u - cost) `quot` 2) 0 3
        shoot a b aim (if headshot then 1 else 0) steady False
      duck
        | not (uCrouch u) && uAp u >= 2 = True <$ onUnit a (\v -> v {uAp = uAp v - 2, uCrouch = True})
        | otherwise = pure False
  lob <- if wantsGrenade then chance' 60 else pure False
  if lob
    then throw a (uX e) (uY e)
    else
      firstOf
        [ -- look for a better firing position first
          if tTries t < 1 && uAp u >= cost + 4 && exposed
            then modify' (\s -> s {tTries = tTries s + 1}) >> position a e (uAp u - cost)
            else pure False
        , do
            -- out of effective range: close the distance instead of staring
            tries <- gets tTries
            if c < 22 && tries < 2
              then modify' (\s -> s {tTries = 2}) >> send a (uX e) (uY e) (uAp u * 2 `quot` 3)
              else pure False
        , if uAp u >= cost && c >= 8 then attack else duck
        ]

-- | Walks toward a point, spending at most the budget.
send :: Int -> Int -> Int -> Int -> Battle Bool
send a x y budget = do
  u <- getUnit a
  flood (uX u) (uY u) True (uCrouch u)
  t <- get
  let affordable = takeWhile (\c -> tReach t ! c <= budget) (route t x y)
      standable c = unitAt t (c `rem` mapN) (c `quot` mapN) == Nothing
      path = reverse (dropWhile (not . standable) (reverse affordable))
  if null path
    then pure False
    else do
      when (uCrouch u && budget > 8) $ onUnit a $ \v -> v {uCrouch = False}
      modify' $ \s -> s {tPath = path, tMover = a}
      pure True

-- | Moves to a nearby tile with better odds against an enemy, if there is one.
position :: Int -> Unit -> Int -> Battle Bool
position a e budget = do
  u <- getUnit a
  flood (uX u) (uY u) False (uCrouch u)
  t <- get
  let score p cost
        | c == 0 || not (sees t p e) = -50
        | otherwise = c + cover t (uX e, uY e) (uX p, uY p) True - cost
        where
          c = chance t p e 0 0 False
      options =
        [ (score u {uX = x, uY = y} c, (x, y))
        | y <- [max 0 (uY u - 6) .. min mapN (uY u + 7) - 1]
        , x <- [max 0 (uX u - 6) .. min mapN (uX u + 7) - 1]
        , let c = tReach t ! cell x y
        , c > 0 && c <= budget && unitAt t x y == Nothing
        ]
      better (top, best) (q, p) = if q > top then (q, Just p) else (top, best)
  case snd (foldl' better (score u 0 + 10, Nothing) options) of
    Nothing -> pure False
    Just (x, y) -> True <$ put t {tPath = route t x y, tMover = a}

-- | One 60 Hz tick: animation first, then whoever is acting.
stepTac :: Battle ()
stepTac = do
  modify' $ \t ->
    t { tUnits = mapS (\u -> if uMv u > 0 || uHurt u > 0 then u {uMv = dec (uMv u), uHurt = dec (uHurt u)} else u) (tUnits t)
      , tTracers = Seq.filter ((< 14) . tcT) (mapS (\k -> k {tcT = tcT k + 1}) (tTracers t))
      , tBlasts = Seq.filter ((< 34) . bT) (mapS (\b -> b {bT = bT b + 1}) (tBlasts t))
      , tFloats = Seq.filter ((< 60) . fltT) (mapS (\f -> f {fltT = fltT f + 1}) (tFloats t))
      , tMsgT = dec (tMsgT t)
      , tBanner = dec (tBanner t)
      , tCamX = tCamX t + (tToX t - tCamX t) * 0.14
      , tCamY = tCamY t + (tToY t - tCamY t) * 0.14
      }
  lobs 0
  t <- get
  let act
        | tDone t /= Fighting = put t {tDoneT = tDoneT t + 1}
        | tWait t > 0 = put t {tWait = tWait t - 1}
        | not (Seq.null (tLobs t)) = pure ()
        | foesLeft t == 0 = put t {tDone = Victory} >> snd' SfxPower
        | mercsLeft t == 0 = put t {tDone = Defeat}
        | tMover t >= 0 = if null (tPath t) then put t {tMover = -1} else advance
        | tTurn t == Mercs = when (tSel t < 0 || not (uAlive (unit t (tSel t)))) replan
        | otherwise = computer
  act
  where
    dec n = if n > 0 then n - 1 else n
    lobs n = do
      t <- get
      when (n < Seq.length (tLobs t)) $ do
        let l = (\q -> q {lT = lT q - 1}) (Seq.index (tLobs t) n)
        if lT l <= 0
          then put t {tLobs = swapRemove n (tLobs t)} >> explode l >> lobs n
          else put t {tLobs = Seq.update n l (tLobs t)} >> lobs (n + 1)

-- | Computer sides act one unit at a time.
computer :: Battle ()
computer = do
  t <- get
  let k = tCur t
      u = unit t k
  if k >= Seq.length (tUnits t)
    then nextSide
    else do
      busy <- if uTeam u == tTurn t && uAlive u then think k else pure False
      if busy
        then do
          v <- getUnit k
          when (uSeen v || uTeam v == Militia) $ focus (uX v) (uY v)
        else modify' (\s -> s {tCur = tCur s + 1, tTries = 0}) >> computer

-- | One automatic decision for the player's side, used by playtests.
botAct :: Battle ()
botAct = do
  n <- gets (Seq.length . tUnits)
  acted <- firstOf (map consider [0 .. n - 1])
  unless acted $ do
    modify' $ \t -> t {tCur = -1}
    fighting <- gets tCombat
    -- nothing sensible to do: make noise and let them come
    if fighting then endTurn else beginCombat
  where
    consider n = do
      t0 <- get
      let u = unit t0 n
      if not (uAlive u && uTeam u == Mercs && (not (tCombat t0) || uAp u >= 6))
        then pure False
        else do
          put t0 {tSel = n}
          replan
          loaded <- if uAmmo u <= 0 then reload n else pure False
          t <- get
          let shootable = [v | Just v <- [target t n], chance t u (unit t v) 2 0 False >= 14]
          acted <-
            if loaded
              then pure True
              else case shootable of
                _ : _ -> do
                  -- the player's side gets the same brain the regime uses
                  when (tCur t /= n) $ put t {tCur = n, tTries = 0}
                  think n
                []
                  | tDefend t && tRound t < 12 -> if uCrouch u then pure False else True <$ stance n
                  | uCrouch u && uAp u >= 4 -> True <$ stance n
                  | otherwise -> approach t u
          unless acted $ onUnit n $ \v -> v {uAp = min (uAp v) 5}
          pure acted
    -- close in on the nearest living foe
    approach t u =
      let spots =
            [ (tReach t ! cell x y, (x, y))
            | e <- unitList t
            , uAlive e && uTeam e == Regime
            , y <- [max 0 (uY e - 5) .. min mapN (uY e + 6) - 1]
            , x <- [max 0 (uX e - 5) .. min mapN (uX e + 6) - 1]
            , dist x y (uX e) (uY e) <= wRange (weapon (uWpn u)) * 2 `quot` 3
            , tReach t ! cell x y > 0 && tReach t ! cell x y < 9999
            , los t x y (uX e) (uY e) /= Nothing
            ]
          nearest (top, best) (c, p) = if c < top then (c, Just p) else (top, best)
       in case snd (foldl' nearest (9999, Nothing) spots) of
            Nothing -> pure False
            Just (x, y) -> firstOf [go (c `rem` mapN) (c `quot` mapN) | c <- reverse (route t x y), not (tCombat t) || tReach t ! c <= uAp u - 4]
