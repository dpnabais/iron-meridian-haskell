-- | Drawing the shooter: the ground below, everything in the air, and the cockpit panel.
module Iron.Draw.AirView (drawAir) where

import Control.Monad
import Data.Array.Base
import Iron.Base.Color
import Iron.Base.Maths
import Iron.Draw.Art
import Iron.Draw.Canvas
import Iron.Draw.Model
import Iron.Rules.Air
import Iron.Rules.Data
import Iron.Rules.Scenery
import Iron.Rules.Types

scenery :: Air -> Canvas -> Int -> Paint ()
scenery a c scroll = when (numElements (aBg a) > 0) $
  plot (clip c 0 0 fieldW screenH) $ \y ->
    let !by = ((y + off) `rem` bgH) * fieldW
        !cy = ((y + co) `rem` bgH) * fieldW
     in \x ->
          let !p = unsafeAt (aBg a) (by + x)
              !w = fromIntegral (unsafeAt (aCloud a) (cy + x)) :: Int
           in if w > 0 then mix p 0xdfe8f0 w else p
  where
    !off = (bgH - scroll `rem` bgH) `rem` bgH
    !co = (bgH - (scroll * 9 `quot` 4) `rem` bgH) `rem` bgH

drawAir :: Air -> Art -> Canvas -> Int -> Paint ()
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
    if fK f == Turret
      then do
        let fx = trunc (fX f) + sh
            fy = trunc (fY f)
            an = atan2f (aY a - fY f) (aX a - fX f)
        blitC c (ship art STurret) fx fy 0xffffff (fFlash f * 50)
        forM_ [-1, 0, 1] $ \k -> line c (fx + k) fy (fx + k + trunc (cosf an * 13)) (fy + trunc (sinf an * 13)) 0x24281e
      else do
        let s = ship art (craftSprite (fK f))
        shadow c s (trunc (fX f) - sprW s `quot` 2 + 14) (trunc (fY f) - sprH s `quot` 2 + 22) 0 80
  when (phase /= Lost) $ shadow c hull (px - 17 + 14) (py - 18 + 22) 0 80
  forM_ (aFoes a) $ \f -> when (fK f /= Turret) $ do
    blitC c (ship art (craftSprite (fK f))) (trunc (fX f) + sh) (trunc (fY f)) 0xffffff (fFlash f * 60)
    when (isBoss (fK f) && fHp f * 3 < fMax f && ticks `rem` 6 < 3) $ glow c (trunc (fX f) + 30) (trunc (fY f) - 8) 14 0xff5010
  forM_ (aDrops a) $ \d -> do
    glow c (trunc (dX d)) (trunc (dY d)) (14 + dT d `quot` 6 `rem` 4) 0x504018
    blitC c (ship art (pickupSprite (dK d))) (trunc (dX d)) (trunc (dY d)) 0 0
  forM_ (aMine a) (drawShot c sh)
  when (phase /= Lost) $ do
    when (phase /= BossFight || even ticks || aSafe a == 0) $ do
      let fl = 8 + ticks `rem` 3 * 2
      glow c (px - 6) (py + 17) fl 0x3070ff
      glow c (px + 6) (py + 17) fl 0x3070ff
    blitC c hull px py 0xff4020 (if aShield a <= 0 && aSince a < 10 then 140 else 0)
    when (pPod (aShip a) /= NoPods) $ forM_ [-24, 24] $ \dx -> blitC c (ship art SPod) (px + dx) (py + 4) 0 0
    when (aFlash a > 0) $ ring c px py 21 0x60c0ff >> ring c px py 22 0x2060c0
  forM_ (aSparks a) (drawSpark c sh)
  forM_ (aTheirs a) (drawShot c sh)
  when (phase == BossFight) $ do
    forM_ (aFoes a) $ \f -> when (isBoss (fK f)) $ do
      textC c half 5 (if fK f == SiegePlatform then "SIEGE PLATFORM" else "ASSAULT CARRIER") 0xffc0a0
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

cockpit :: Air -> Canvas -> Paint ()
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
  text c (x + 4) 163 (podName (podDef (pPod s))) 0xc0d0e0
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

craftSprite :: Craft -> ShipSprite
craftSprite k = case k of
  Drone -> SDrone
  Fighter -> SFighter
  Bomber -> SBomber
  Interceptor -> SDart
  Gunship -> SGunship
  Turret -> STurret
  Carrier -> SBoss
  SiegePlatform -> SFort

pickupSprite :: Pickup -> ShipSprite
pickupSprite k = case k of
  Salvage -> SCash
  PowerOrb -> SPower
  RepairKit -> SRepair
