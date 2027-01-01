-- | What a soldier can do: shoot, reload, throw, heal, crouch and walk, and the damage that follows.
module Iron.Rules.Tac.Orders
  ( Trigger (..), shoot, reload, throw, heal, stance, go, advance, explode, bleedOut, grenadeAp, grenadeRange
  ) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Sequence ((|>))
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Rules.Data
import Iron.Rules.Grid
import Iron.Rules.Tac.Sight
import Iron.Rules.Tac.State
import Iron.Rules.Types

-- Damage ----------------------------------------------------------------------

-- | Damage below zero that nobody survives.
bleedOut :: Int
bleedOut = -20

kill :: UnitId -> UnitId -> Battle ()
kill v by = do
  u <- getUnit v
  -- a merc who is only just down can be carried out if the battle is won
  let ours = uTeam u == Mercs
      isDown = ours && uHp u > bleedOut
  onUnit v $ \w -> w {uAlive = False, uMv = 0, uHp = if isDown then uHp w else if ours then bleedOut else 0}
  pop (uX u) (uY u) (if isDown then "DOWN" else "KILLED") 0xff4030
  onUnit by $ \w -> w {uKills = uKills w + 1, uXp = uXp w + 22 + uLvl u * 5}
  when (uTeam u == Regime) $ do
    dropped <- chance' 34
    when dropped $ modify' $ \t -> t {tLoot = tLoot t |> uWpn u}
  forM_ (uMerc u) $ \m -> tell (nick m ++ if isDown then " is down! Win the battle to save them." else " is dead.")
  modify' $ \t -> if tMover t == Just v then t {tPath = [], tMover = Nothing} else t

wound :: UnitId -> Int -> UnitId -> Battle ()
wound v dmg by = do
  u <- getUnit v
  when (uAlive u) $ do
    onUnit v $ \w -> w {uHp = uHp w - dmg, uHurt = 12, uAlert = True}
    pop (uX u) (uY u) ('-' : show dmg) 0xff8060
    snd' SfxHurt
    when (uHp u - dmg <= 0) $ kill v by

-- | Damages the object on a tile.
chip :: Int -> Int -> Int -> UnitId -> Battle ()
chip x y dmg by = when (onMap x y) $ do
  t <- get
  let k = cell x y
      o = gridAt (tObj t) k
      hp = gridAt (tObjHp t) k - dmg
  unless (o == Empty || o == Rubble) $ do
    put t {tObjHp = setAt k hp (tObjHp t), tObj = if hp <= 0 then setAt k (if o == Bush then Empty else Rubble) (tObj t) else tObj t}
    when (hp <= 0 && o == Barrel) $ modify' $ \s -> s {tLobs = tLobs s |> Lob x y x y 3 by}

-- | Whether a shot was decided on, or snatched during somebody else's move.
data Trigger = Chosen | Interrupting deriving (Eq)

-- | One unit fires at another. Returns False if the shot is not possible.
shoot :: UnitId -> UnitId -> Aim -> Trigger -> Battle Bool
shoot a b wanted trigger = do
  t <- get
  let s = unit t a
      v = unit t b
      w = weapon (uWpn s)
      burst = aimBurst wanted && wBurst w > 0
      aim = wanted {aimBurst = burst}
      cost = shotAp s aim
      pct = chance t s v aim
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
                zoned = case aimZone aim of
                  Head -> base * 19 `quot` 10
                  Legs -> base * 7 `quot` 10
                  Body -> base
                -- pellets spread out
                spent = if uWpn s == Breacher then zoned - range' * 4 else zoned
            when (aimZone aim == Legs) $ onUnit b $ \u -> u {uAp = max (uAp u - 6) 0}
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
      when (trigger == Interrupting) $ pop (uX s) (uY s) "INTERRUPT" 0xffe060
      snd' SfxRifle
      when (n > 1) $ snd' SfxRifle
      wait' (24 + n * 4)
      noiseAt (uX s) (uY s) 18
      beginCombat
      void look
      pure True

reload :: UnitId -> Battle Bool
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

throw :: UnitId -> Int -> Int -> Battle Bool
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
  everybody <- gets unitIds
  forM_ everybody $ \n -> do
    u <- getUnit n
    let d = dist (uX u) (uY u) x0 y0
    when (uAlive u && d <= 2) $ do
      roll <- draw' (rangeR (-6) 6)
      wound n (max (52 - d * 15 + roll - uArmor u * 6) 4) (lBy l)
  modify' $ \t -> t {tWait = max (tWait t) 26}
  void look
  replan

heal :: UnitId -> UnitId -> Battle Bool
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
stance :: UnitId -> Battle ()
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
  case (tSel t, costTo (tReach t) (cell x y)) of
    (Just n, Just cost)
      | cost > 0 && (not (tCombat t) || cost <= uAp (unit t n)) -> True <$ put t {tPath = route (tReach t) (cell x y), tMover = Just n}
    _ -> pure False

-- | Anyone with action points left may fire on an enemy crossing their view.
interrupts :: UnitId -> Battle ()
interrupts v = do
  fighting <- gets tCombat
  everybody <- gets unitIds
  when fighting $ try' everybody
  where
    try' [] = pure ()
    try' (i : others) = do
      t <- get
      let o = unit t i
          u = unit t v
          able =
            uAlive o && hostile (uTeam o) (uTeam u) && uAmmo o > 0 && uAp o >= shotAp o snapShot && sees t o u
              && apart o u <= wRange (weapon (uWpn o))
              && chance t o u snapShot >= 25
      when (uAlive u) $ do
        quick <- if able then chance' (16 + uLvl o * 5) else pure False
        if quick then void (shoot i v snapShot Interrupting) else try' others

-- | Takes the next step of the walking unit's path.
advance :: UnitId -> Cell -> [Cell] -> Battle ()
advance m c rest = do
  t <- get
  let (x, y) = cellXY c
      u = unit t m
      cost = stepCost (x /= uX u && y /= uY u) (gridAt (tObj t) c) (uCrouch u)
      frames = if uTeam u == Regime && not (uSeen u) then 1 else 8
      stop = modify' $ \s -> s {tPath = [], tMover = Nothing}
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
