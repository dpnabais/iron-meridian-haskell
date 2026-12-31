-- | Drawing the ground battle, and turning clicks and keys into orders.
module Iron.Draw.TacView (tileAt, drawTac, inputTac, armAct) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Maybe
import qualified Data.Sequence as Seq
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Draw.Art
import Iron.Draw.Canvas
import Iron.Draw.Model
import Iron.Rules.Data
import Iron.Rules.Grid
import Iron.Rules.Input
import Iron.Rules.Tac
import Iron.Rules.Types

-- | The height of the battlefield above the command bar.
fieldH :: Int
fieldH = 298

-- | Where a map position lands on the screen.
sx, sy :: Tac -> Float -> Float -> Int
sx t x y = roundI ((x - y) * 16 - tCamX t) + 340
sy t x y = roundI ((x + y) * 8 - tCamY t) + 150

-- | The top of a tile's diamond.
tileX, tileY :: Tac -> Int -> Int -> Int
tileX t x y = sx t (i2f x) (i2f y)
tileY t x y = sy t (i2f x) (i2f y)

-- | The tile under a screen point.
tileAt :: Tac -> Int -> Int -> (Int, Int)
tileAt t mx my = (floorI ((a + b) / 2 + 0.5), floorI ((b - a) / 2 + 0.5))
  where
    a = (i2f (mx - 340) + tCamX t) / 16
    b = (i2f (my - 150 - 8) + tCamY t) / 8

-- | The visible unit under a screen point.
unitUnder :: Tac -> Int -> Int -> Maybe UnitId
unitUnder t mx my = snd (foldl' front (-1, Nothing) (indexed t))
  where
    front (deep, best) (n, u)
      | shown u && abs (mx - x) <= 9 && my > y - 27 && my < y + 5 && uX u + uY u > deep = (uX u + uY u, Just n)
      | otherwise = (deep, best)
      where
        x = tileX t (uX u) (uY u)
        y = tileY t (uX u) (uY u) + 8

shown :: Unit -> Bool
shown u = uAlive u && (uTeam u /= Regime || uSeen u)

-- | Where a unit is drawn, between tiles while walking.
pos :: Tac -> Unit -> (Int, Int)
pos t u
  | uMv u == 0 = (tileX t (uX u) (uY u), tileY t (uX u) (uY u) + 8)
  | otherwise = (sx t x y, sy t x y + 8)
  where
    k = i2f (uMv u) / 8
    x = i2f (uX u) + i2f (uFx u - uX u) * k
    y = i2f (uY u) + i2f (uFy u - uY u) * k

diamond :: Canvas -> Int -> Int -> Color -> Int -> Paint ()
diamond c x y col k = range 0 16 $ \j -> do
  let w = 16 - abs (2 * j - 15)
  rectMix c (x + 16 - w) (y + j) (w * 2) 1 col k

diamondEdge :: Canvas -> Int -> Int -> Color -> Paint ()
diamondEdge c x y col = do
  line c (x + 15) y x (y + 8) col
  line c (x + 16) y (x + 31) (y + 8) col
  line c x (y + 8) (x + 15) (y + 15) col
  line c (x + 31) (y + 8) (x + 16) (y + 15) col

drawMan :: Tac -> Art -> Canvas -> Int -> Unit -> Paint ()
drawMan t art c ticks u = do
  let (x, y) = pos t u
      side = case uTeam u of
        Mercs -> OurSide
        Militia -> MilitiaSide
        Regime -> if uElite u then PalaceGuard else RegimeSide
      pose
        | not (uAlive u) = Dead
        | uMv u > 0 = if even (uMv u `quot` 4 + uX u + uY u) then WalkA else WalkB
        | uCrouch u = Crouch
        | otherwise = Stand
  when (uAlive u) $ discMix c x (y + 1) 9 4 0 90
  blitC c (manSprite art side pose (uDir u)) x (y - 15) 0xff3020 (uHurt u * 18)
  when (uAlive u) $ do
    rect c (x - 9) (y - 36) 18 3 0x080808
    rect c (x - 8) (y - 35) (max (uHp u * 16 `quot` max (uMaxHp u) 1) 1) 1 (case uTeam u of Regime -> 0xff4838; Militia -> 0x60a0ff; Mercs -> 0x70e050)
    when (uTeam u == Regime && not (uAlert u) && even (ticks `quot` 20)) $ textC c x (y - 46) "z" 0xa0a0a0

drawTac :: Tac -> Art -> Canvas -> Input -> Int -> Paint ()
drawTac t art c0 i ticks = do
  let c = clip c0 0 0 screenW fieldH
      (hx, hy) = tileAt t (iMx i) (iMy i)
      hover = unitUnder t (iMx i) (iMy i)
      -- the selected soldier, while it is up to the player what they do
      active = if tTurn t == Mercs && tMover t == Nothing && tDone t == Fighting then unit t <$> tSel t else Nothing
      blink n = even (ticks `quot` n)
      visible x y = gridAt (tVis t) (cell x y)
      man = drawMan t art c ticks
  rect c 0 0 screenW fieldH 0x0b1014
  forM_ tiles $ \(x, y) -> do
    let px = tileX t x y - 16
        py = tileY t x y
        g = gridAt (tGround t) (cell x y)
    when (px > -32 && px < screenW && py > -16 && py < 300) $ do
      blit c (groundTile art g (fromIntegral (hash2 x y 1 `rem` 4))) px py
      when (g == Water && (ticks `quot` 20 + x * 3 + y * 5) `rem` 11 == 0) $ rectMix c (px + 12) (py + 7) 8 1 0xffffff 90
      unless (visible x y) $ diamond c px py 0x05080c 110
      forM_ active $ \su -> case tAct t of
        Shooting | tCombat t -> forM_ (costTo (tReach t) (cell x y)) $ \r ->
          when (r > 0 && r <= uAp su) $ diamond c px py (if r <= uAp su - shotAp su snapShot then 0x50ff70 else 0xffd040) 34
        Grenade | dist (uX su) (uY su) x y <= grenadeRange && isJust (los t (uX su) (uY su) x y) -> diamond c px py 0xff6030 44
        _ -> pure ()
  -- the planned route
  forM_ active $ \su -> when (tAct t == Shooting && isNothing hover && onMap hx hy && iMy i < fieldH) $ do
    let ok = any (\r -> r > 0 && (not (tCombat t) || r <= uAp su)) (costTo (tReach t) (cell hx hy))
    when ok $ forM_ (route (tReach t) (cell hx hy)) $ \k -> do
      let (x, y) = cellXY k
      disc c (tileX t x y) (tileY t x y + 8) 2 1 0xffffff
    diamondEdge c (tileX t hx hy - 16) (tileY t hx hy) (if ok then 0xe0ffe0 else 0x905040)
  forM_ (tSel t) $ \sel -> do
    let (qx, qy) = pos t (unit t sel)
    diamondEdge c (qx - 16) (qy - 8) (if blink 15 then 0xffff80 else 0xc0a030)
  when (isJust active && tAct t == Grenade && onMap hx hy) $
    forM_ [hy - 2 .. hy + 2] $ \y -> forM_ [hx - 2 .. hx + 2] $ \x ->
      when (onMap x y && dist x y hx hy <= 2) $ diamond c (tileX t x y - 16) (tileY t x y) 0xff2010 80
  forM_ (tUnits t) $ \u -> when (not (uAlive u) && (uTeam u /= Regime || visible (uX u) (uY u))) $ man u
  -- standing things, back to front; walls and trees in front of someone turn to glass
  let glass =
        marked
          [ cell x y
          | u <- unitList t
          , shown u
          , k <- [0, 1]
          , (dx, dy) <- [(k + 1, k + 1), (k + 1, k), (k, k + 1)]
          , let x = uX u + dx
                y = uY u + dy
          , onMap x y
          ]
  forM_ [0 .. 2 * mapN - 2] $ \s -> do
    forM_ [max 0 (s - mapN + 1) .. min mapN (s + 1) - 1] $ \x -> do
      let y = s - x
          k = cell x y
          o = gridAt (tObj t) k
          px = tileX t x y
          py = tileY t x y + 16
      when (o /= Empty && px > -30 && px < screenW + 30 && py > -10 && py < 370) $ do
        let b = objSprite art o
            up = case o of
              Tree -> 4
              Sandbags -> 1
              Bush -> 1
              Rock -> -1
              Barrel -> 3
              _ -> 0
            bx = px - sprW b `quot` 2
            by = py - sprH b - up
        if gridAt glass k && sprH b > 34
          then blitMix c b bx by 95
          else do
            blit c b bx by
            unless (gridAt (tVis t) k) $ shadow c b bx by 0x05080c 90
    forM_ (tUnits t) $ \u -> do
      let front = if uMv u > 0 then max (uX u + uY u) (uFx u + uFy u) else uX u + uY u
      when (front == s && shown u) $ man u
  when (tNight t) $ rectMix c 0 0 screenW fieldH 0x060c24 118
  forM_ (tTracers t) (drawTracer c)
  forM_ (tLobs t) $ \l -> when (lXa l /= lXb l || lYa l /= lYb l) $ do
    let u = i2f (26 - lT l) / 26
        x = i2f (lXa l) + i2f (lXb l - lXa l) * u
        y = i2f (lYa l) + i2f (lYb l - lYa l) * u
    disc c (sx t x y) (sy t x y + 6 - trunc (u * (1 - u) * 160)) 2 2 0x203018
  forM_ (tBlasts t) $ \b -> do
    let x = tileX t (bX b) (bY b)
        y = tileY t (bX b) (bY b)
    when (bT b < 18) $ glow c x (y - bT b `quot` 2) (58 - bT b * 2) (shade 0xffb050 (300 - bT b * 12))
    forM_ [0 .. 8] $ \k -> do
      let a = i2f k * 0.7
          d = i2f (bT b) * 1.3
      discMix c (x + trunc (cosf a * d)) (y - bT b + trunc (sinf a * d * 0.5)) 9 7 0x3a342e (max 0 (170 - bT b * 5))
  forM_ (tFloats t) $ \f -> when (fltT f >= 0) $
    textC c (tileX t (fltX f) (fltY f)) (tileY t (fltX f) (fltY f) - 34 - fltT f `quot` 3) (fltS f) (fltCol f)
  -- targeting card
  forM_ ((,) <$> active <*> hover) $ \(su, h) -> do
    let v = unit t h
        (x, y) = pos t v
        pct = chance t su v (tAim t)
        cost = shotAp su (tAim t)
        bx = iclamp (x + 20) 2 (screenW - 124)
        by = iclamp (y - 44) 16 240
    when (uTeam v == Regime && tAct t == Shooting) $ do
      ring c x (y - 14) 15 0xff5040
      ring c x (y - 14) 16 0x601810
      panel c bx by 120 46
      text c (bx + 6) (by + 6) (if uElite v then "Palace Guard" else "Regime soldier") 0xffb0a0
      text c (bx + 6) (by + 17) (wName (weapon (uWpn v))) 0xb0b8c0
      text c (bx + 6) (by + 31) (show pct ++ "% hit") (if pct >= 60 then 0x80ff80 else if pct >= 30 then 0xffe070 else 0xff7060)
      textR c (bx + 114) (by + 31) (show cost ++ " AP") (if cost <= uAp su then 0xffffff else 0xff5040)
  let mid = screenW `quot` 2
      foe = tTurn t == Regime
  if tBanner t > 0
    then do
      rectMix c 0 118 screenW 34 0 (min (tBanner t * 6) 140)
      bigC c mid 124 (if foe then "ENEMY TURN" else "YOUR TURN") 3 0xffffff (if foe then 0xc03020 else 0x50a040)
    else when (foe && tDone t == Fighting) $ textC c mid 20 "- ENEMY MOVING -" (if blink 20 then 0xff7060 else 0xb04030)
  case tDone t of
    Fighting -> pure ()
    Victory -> bigC c mid 110 "SECTOR SECURE" 4 0xf0ffd0 0x50a030
    Defeat -> bigC c mid 110 "SQUAD LOST" 4 0xffd0a0 0xc02010
    Retreated -> bigC c mid 110 "FALLING BACK" 4 0xffffff 0x708090
  where
    drawTracer c k = when (tcT k >= 0) $ do
      let xa = sx t (tcXa k) (tcYa k)
          ya = sy t (tcXa k) (tcYa k) - 10
          xb = sx t (tcXb k) (tcYb k)
          yb = sy t (tcXb k) (tcYb k) - (if tcHit k then 8 else 0)
          u = tcT k * 60
          along a b n = a + (b - a) * n `quot` 300
      when (tcT k < 5) $ do
        lineAdd c (along xa xb u) (along ya yb u) (along xa xb (u + 60)) (along ya yb (u + 60)) 0xffe080
        lineAdd c xa ya xb yb 0x302408
      when (tcT k < 4) $ glow c xa ya (16 - tcT k * 3) 0xffb040
      when (tcT k >= 4) $ glow c xb yb (12 - tcT k `quot` 2) (if tcHit k then 0xc01010 else 0x908060 :: Color)

-- Orders ----------------------------------------------------------------------

-- | Toggles grenade or first-aid targeting.
armAct :: Act -> Battle ()
armAct k = do
  t <- get
  let arm s = put t {tAct = k} >> tell s
  if tAct t == k
    then put t {tAct = Shooting}
    else forM_ (unit t <$> tSel t) $ \u -> case k of
      Shooting -> put t {tAct = Shooting}
      Grenade
        | uGren u == 0 -> tell "No grenades left."
        | otherwise -> arm "Grenade: click a target tile (9 AP)."
      FirstAid
        | uKits u == 0 -> tell "No medkits left."
        | otherwise -> arm "First aid: click a wounded neighbour (10 AP)."

inputTac :: Input -> Battle ()
inputTac i = do
  when (down i kLeft || iMx i <= 2) $ pan (-7) 0
  when (down i kRight || iMx i >= screenW - 3) $ pan 7 0
  when (down i kUp || iMy i <= 1) $ pan 0 (-6)
  when (down i kDown || iMy i >= screenH - 2) $ pan 0 6
  t <- get
  when (tDone t == Fighting && tTurn t == Mercs) $
    if isJust (tMover t)
      then -- a click cancels a long walk
        when (iRclick i || hit i kEsc) $ put t {tPath = []}
      else forM_ (tSel t) $ \sel -> when (tWait t <= 0 && uAlive (unit t sel)) $ orders sel
  where
    pan dx dy = modify' $ \t -> t {tToX = min (max (tToX t + dx) (-420)) 420, tToY = min (max (tToY t + dy) 0) 420}
    key ch = hit i (letter ch)
    onAim f = modify' $ \t -> t {tAim = f (tAim t)}
    orders a = do
      wpn <- gets (weapon . uWpn . (`unit` a))
      when (iWheel i > 0) $ onAim $ \a -> a {aimExtra = min (aimExtra a + 1) 3}
      when (iWheel i < 0) $ onAim $ \a -> a {aimExtra = max (aimExtra a - 1) 0}
      forM_ [0 .. 3] $ \k -> when (hit i (digit (k + 1))) $ onAim $ \a -> a {aimExtra = k}
      when (key 'Z') $ onAim $ \a -> a {aimZone = next (aimZone a)}
      when (key 'F' && wBurst wpn > 0) $ onAim $ \a -> a {aimBurst = not (aimBurst a)}
      when (key 'C') $ stance a
      when (key 'R') $ void (reload a)
      when (key 'G') $ armAct Grenade
      when (key 'H') $ armAct FirstAid
      if hit i kTab || hit i kSpace
        then nextMerc
        else
          if hit i kEnter || key 'E'
            then endTurn
            else do
              when (hit i kEsc || iRclick i) $ modify' $ \t -> t {tAct = Shooting}
              when (iClick i && iMy i < fieldH && iMy i >= 14) $ click a
    click a = do
      t <- get
      let (x, y) = tileAt t (iMx i) (iMy i)
          target = unitUnder t (iMx i) (iMy i)
          u = unit t a
          disarm = modify' $ \s -> s {tAct = Shooting}
      case tAct t of
        Grenade -> do
          let (gx, gy) = maybe (x, y) (\h -> (uX (unit t h), uY (unit t h))) target
          thrown <- throw a gx gy
          if thrown then disarm else tell "Out of range, blocked, or not enough AP."
        FirstAid -> do
          healed <- maybe (pure False) (heal a) target
          if healed then disarm else tell "Pick a wounded soldier on a neighbouring tile."
        Shooting -> case target of
          Just h -> case uTeam (unit t h) of
            Mercs -> selectUnit h
            Militia -> pure ()
            Regime -> do
              let v = unit t h
              if uAmmo u <= 0
                then tell "Magazine empty. Press R to reload."
                else
                  if isNothing (los t (uX u) (uY u) (uX v) (uY v))
                    then tell "No line of fire from here."
                    else do
                      fired <- shoot a h (tAim t) Chosen
                      unless fired $ tell "Not enough action points."
              replan
          Nothing -> when (onMap x y && not (Seq.null (tUnits t))) $ do
            going <- go x y
            unless going $ tell (if tCombat t then "Cannot reach that tile this turn." else "No way through.")
