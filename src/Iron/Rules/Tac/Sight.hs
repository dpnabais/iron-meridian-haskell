-- | Who can walk where, who sees whom, and how likely a shot is to hit.
module Iron.Rules.Tac.Sight
  ( stepCost, Crowd (..), explore, exploreFrom, replan, nextMerc, selectUnit, focus
  , los, lineTo, dist, apart, sees, cover, chance, shotAp, maxAp, face
  , look, spot, noiseAt, beginCombat, pop
  ) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Foldable
import Data.Maybe
import Data.Sequence ((|>))
import qualified Data.Sequence as Seq
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Rules.Data
import Iron.Rules.Grid
import Iron.Rules.Tac.State
import Iron.Rules.Types

-- Movement maps ---------------------------------------------------------------

stepCost :: Bool -> Object -> Bool -> Int
stepCost diagonal o crouching = (if diagonal then 3 else 2) + (if o == Bush || o == Rubble then 1 else 0) + (if crouching then 1 else 0)

-- | Whether a route has to go round people or may pass through them.
data Crowd = AroundPeople | ThroughPeople deriving (Eq)

-- | Works out where somebody could walk from a tile, and leaves it in 'tReach'. Foes the player has not
-- seen do not get in the way, since that would give them away.
explore :: Cell -> Crowd -> Bool -> Battle ()
explore from crowd crouching = modify' $ \t ->
  let blocked c = solid (gridAt (tObj t) c)
      taken = marked [under u | crowd == AroundPeople, u <- unitList t, uAlive u && (uTeam u /= Regime || uSeen u || tTurn t /= Mercs)]
      open c = passable t c && not (gridAt taken c)
   in t {tReach = flood blocked open (\diagonal c -> stepCost diagonal (gridAt (tObj t) c) crouching) from}

-- Sight and odds --------------------------------------------------------------

-- | Nothing when the line is blocked, otherwise the accuracy lost to foliage on the way.
los :: Tac -> Int -> Int -> Int -> Int -> Maybe Int
los t xa ya xb yb = go 1 0 Nothing
  where
    !n = max (abs (xb - xa)) (abs (yb - ya)) * 2
    go :: Int -> Int -> Maybe Cell -> Maybe Int
    go !i !pen !lastK
      | i >= n = if pen > 60 then Nothing else Just pen
      | otherwise =
          -- round half up in both directions so that sight is mutual
          let !x = (xa * n * 2 + (xb - xa) * i * 2 + n) `quot` (2 * n)
              !y = (ya * n * 2 + (yb - ya) * i * 2 + n) `quot` (2 * n)
              !k = cell x y
              !o = gridAt (tObj t) k
           in if Just k == lastK || (x == xa && y == ya) || (x == xb && y == yb)
                then go (i + 1) pen lastK
                else
                  if opaque o
                    then Nothing
                    else go (i + 1) (pen + (if o == Tree then 22 else if o == Bush then 6 else 0)) (Just k)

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
      | gridAt (tObj t) (under u) /= Bush = 0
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
    obj i j = if onMap i j then gridAt (tObj t) (cell i j) else Empty
    o = obj (x + dx) (y + dy)
    straight
      | o == Tree || o == Rock || o == Wall = 26
      | lowCover o = if crouch then 42 else 22
      | otherwise = 0

-- | Percent chance that one round finds its mark.
chance :: Tac -> Unit -> Unit -> Aim -> Int
chance t a b aim = case lineTo t a b of
  Nothing -> 0
  Just block ->
    iclamp
      ( uMrk a * 8 `quot` 10 + uLvl a * 2 + wAcc w + aimExtra aim * 9 + 8
          - (if d > near then (d - near) * 44 `quot` max near 1 else 0)
          - (if wRange w > 20 && d < 5 then 24 else 0)
          + (if d <= 2 then 14 else 0)
          - block
          - cover t (uX a, uY a) (uX b, uY b) (uCrouch b)
          - (if uCrouch b then 7 else 0)
          + (if uCrouch a then 7 else 0)
          - (if tNight t then max 0 (d - 5) * 2 else 0)
          - (case aimZone aim of Head -> 22; Legs -> 4; Body -> 0)
          - (if aimBurst aim then 13 else 0)
          - (if uHp a * 2 < uMaxHp a then 8 else 0)
      )
      2
      96
  where
    w = weapon (uWpn a)
    d = apart a b
    near = wRange w `quot` 2

shotAp :: Unit -> Aim -> Int
shotAp u aim = wAp (weapon (uWpn u)) + aimExtra aim * 2 + if aimBurst aim then 3 else 0

maxAp :: Unit -> Int
maxAp u = max (14 + uAgi u `quot` 8 + uLvl u - if uHp u * 2 < uMaxHp u then 4 else 0) 8

-- | The facing nearest to a direction.
face :: Int -> Int -> Facing
face dx dy = fromMaybe East (find ((== (sx, sy)) . step) every)
  where
    sx = if abs dx * 2 < abs dy then 0 else sgn dx
    sy = if abs dy * 2 < abs dx then 0 else sgn dy

pop :: Int -> Int -> String -> Color -> Battle ()
pop x y s col = modify' $ \t ->
  let off = negate 9 * length (filter (\f -> fltX f == x && fltY f == y) (toList (tFloats t)))
   in t {tFloats = tFloats t |> Float' x y s col off}

-- | Recomputes what the player's side can see. Returns how many foes came into view.
look :: Battle Int
look = do
  t <- get
  let r = if tNight t then 9 else 15
      ours = [u | u <- unitList t, uAlive u, uTeam u /= Regime]
      inView (x, y) = or [dist (uX u) (uY u) x y <= r && los t (uX u) (uY u) x y /= Nothing | u <- ours]
      vis = marked [cell x y | (x, y) <- tiles, inView (x, y)]
      spotted u
        | uAlive u && uTeam u == Regime = u {uSeen = any (\o -> sees t o u) ours}
        | otherwise = u
      units = mapS spotted (tUnits t)
      fresh = length [() | (a, b) <- zip (unitList t) (toList units), uAlive a, uTeam a == Regime, uSeen b, not (uSeen a)]
  put t {tVis = vis, tUnits = units}
  pure fresh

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
      put t {tKnown = Just at', tUnits = Seq.mapWithIndex (rouse . UnitId) (tUnits t)}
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
      t {tCombat = True, tQuiet = 0, tPath = [], tMover = Nothing, tTurn = Mercs, tRound = 1, tUnits = mapS (\u -> u {uAp = maxAp u}) (tUnits t), tBanner = 70}
    snd' SfxAlarm
    tell "Contact! You have the initiative."
    replan
    -- frame both sides
    t <- get
    forM_ (tSel t) $ \sel -> do
      let a = unit t sel
          foes = [(apart a u, u) | u <- unitList t, uAlive u, uSeen u, uTeam u == Regime]
          closest (near, best) (d, u) = if d < near then (d, Just u) else (near, best)
      forM_ (snd (foldl' closest (99, Nothing) foes)) $ \u ->
        put t {tToX = i2f ((uX a - uY a + uX u - uY u) * 8), tToY = i2f ((uX a + uY a + uX u + uY u) * 4)}

-- | Refreshes the movement map of the selected unit.
replan :: Battle ()
replan = do
  t <- get
  unless (any (uAlive . unit t) (tSel t)) nextMerc
  gets tSel >>= mapM_ exploreFrom

-- | Where one unit could walk now, going round everybody else.
exploreFrom :: UnitId -> Battle ()
exploreFrom n = do
  u <- getUnit n
  explore (under u) AroundPeople (uCrouch u)

nextMerc :: Battle ()
nextMerc = do
  t <- get
  let everybody = unitIds t
      -- the ones after the selected unit first, then round to the start
      (before, after) = span (<= fromMaybe (UnitId 0) (tSel t)) everybody
  case [i | i <- after ++ before, let u = unit t i, uAlive u, uTeam u == Mercs] of
    i : _ -> selectUnit i
    [] -> put t {tSel = Nothing}

selectUnit :: UnitId -> Battle ()
selectUnit i = do
  u <- getUnit i
  modify' $ \t -> t {tSel = Just i, tAct = Shooting, tAim = (tAim t) {aimBurst = aimBurst (tAim t) && wBurst (weapon (uWpn u)) > 0}}
  focus (uX u) (uY u)
  exploreFrom i

focus :: Int -> Int -> Battle ()
focus x y = modify' $ \t -> t {tToX = i2f ((x - y) * 16), tToY = i2f ((x + y) * 8)}
