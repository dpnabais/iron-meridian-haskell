-- | Every screen of the campaign, drawn and handled in immediate mode.
module Iron.Screens (View (..), Screen, runScreen, drawScreen) where

import Control.Monad
import Control.Monad.Except
import Control.Monad.State.Strict
import Data.Array.Base (unsafeAt)
import Data.Bits
import Data.Foldable
import qualified Data.Sequence as Seq
import Iron.Air
import Iron.Art
import Iron.Canvas
import Iron.Data
import Iron.Game
import Iron.Model
import Iron.Rng
import Iron.Tac
import Iron.TacView
import Iron.Types

-- | What a screen draws with and reads from.
data View = View {vArt :: !Art, vC :: !Canvas, vIn :: !Input}

-- | A screen may leave early with 'done' once a click has changed what is showing.
type Screen = ExceptT () (StateT Game IO)

runScreen :: Screen () -> Game -> IO Game
runScreen s = execStateT (runExceptT s)

done :: Screen a
done = throwError ()

draw :: IO a -> Screen a
draw = liftIO

campaign :: Campaign a -> Screen a
campaign m = state (runState m)

-- | A button that runs an action when it is clicked.
onButton :: View -> Int -> Int -> Int -> Int -> String -> Bool -> Screen () -> Screen ()
onButton v x y w h label on act = do
  clicked <- draw (button (vC v) (vIn v) x y w h label on)
  when clicked act

-- | The same, with a key that does it too.
orKey :: View -> Bool -> Int -> Int -> Int -> Int -> String -> Bool -> Screen () -> Screen ()
orKey v key x y w h label on act = do
  clicked <- draw (button (vC v) (vIn v) x y w h label on)
  when (clicked || key) act

amber, pale, dim :: Color
amber = 0xffd890
pale = 0xc4d0da
dim = 0x8498a8

money :: Int -> String
money n = '$' : show n

clock :: Int -> String
clock h = (if k < 10 then "0" else "") ++ show k ++ ":00"
  where
    k = h `rem` 24

-- | The dimmed island drifting behind the menus.
backdrop :: View -> Screen ()
backdrop v = do
  t <- gets gT
  let m = artMap (vArt v)
      w = sprW m
  draw $ range 0 screenH $ \y -> do
    let !ry = (y * 5 `quot` 7) * w
    range 0 screenW $ \x -> do
      -- drift there and back so the island never shows a seam
      let !u = (x * 5 `quot` 8 + t `quot` 12) `rem` (w * 2)
          !p = unsafeAt (sprPx m) (ry + if u < w then u else w * 2 - 1 - u)
      pokePx (vC v) (y * screenW + x) (mix (p .&. 0xffffff) 0x060a10 176)

header :: View -> Screen ()
header v = do
  g <- get
  let c = vC v
      night = isNight (gHour g)
  draw $ do
    panel c 0 0 screenW 18
    text c 8 6 ("Day " ++ show (day (gHour g)) ++ "  " ++ clock (gHour g)) 0xffffff
    text c 96 6 (if night then "Night" else "Daylight") (if night then 0x90a0ff else 0xffe080)
    text c 170 6 (money (gCash g)) 0xa0ff90
    text c 236 6 ("Income " ++ money (income g) ++ "/day") pale
    text c 376 6 ("Payroll " ++ money (payroll g) ++ "/day") (if payroll g > income g + gCash g then 0xff7060 else pale)
    textR c 632 6 ("Sectors " ++ show (held g) ++ "/35") amber

-- | Draws and runs whatever is showing.
drawScreen :: View -> Screen ()
drawScreen v = do
  mode <- gets gMode
  case mode of
    MTitle -> titleScreen v
    MMap -> mapScreen v
    MHire -> hireScreen v
    MArmory -> armoryScreen v
    MHangar -> hangarScreen v
    MBrief -> briefScreen v
    MAir -> airScreen v
    MGround -> groundScreen v
    MReport -> reportScreen v
    MLost -> endScreen v False
    MWon -> endScreen v True
    MHelp -> helpScreen v

titleScreen :: View -> Screen ()
titleScreen v = do
  backdrop v
  g <- get
  let c = vC v
      art = vArt v
      bob = trunc (sinf (i2f (gT g) * 0.03) * 5)
  draw $ do
    glow c 320 118 120 0x402008
    blitC c (ship art SBoss) 530 (190 + bob) 0 0
    blitC c (ship art SPlayer) 110 (230 - bob) 0 0
    glow c 104 (249 - bob) 9 0x3070ff
    glow c 116 (249 - bob) 9 0x3070ff
    bigC c 320 44 "IRON MERIDIAN" 6 0xfff0b0 0xb04010
    textC c 320 98 "Fly the assault. Fight the ground war. Take back the island." 0xffffff
    forM_ [0 .. 4] $ \k -> blit c (manSprite art 0 Stand (k * 3 `rem` 8)) (180 + k * 56) 128
    panel c 220 176 200 136
  onButton v 236 188 168 18 "NEW CAMPAIGN - EASY" True (startCampaign 0)
  onButton v 236 210 168 18 "NEW CAMPAIGN - NORMAL" True (startCampaign 1)
  onButton v 236 232 168 18 "NEW CAMPAIGN - HARD" True (startCampaign 2)
  onButton v 236 258 168 18 "CONTINUE" (gHasSave g) $ modify' $ \h -> h {gWantLoad = True}
  onButton v 236 284 80 18 "HOW TO PLAY" True (manual MTitle)
  onButton v 324 284 80 18 "QUIT" True $ modify' $ \h -> h {gQuit = True}
  draw $ textC c 320 330 "F11 full screen    M music on/off" dim

manual :: Mode -> Screen ()
manual from = modify' $ \h -> h {gBack = from, gMode = MHelp}

helpScreen :: View -> Screen ()
helpScreen v = do
  backdrop v
  let c = vC v
      l = 32
      r = 334
      para x y s = wrapText c x y 280 s pale
  draw $ do
    panel c 20 14 600 332
    bigC c 320 22 "FIELD MANUAL" 2 0xffffff 0xc08030
    text c l 46 "THE WAR" amber
    y1 <- para l 57 "Capture the Citadel, far east on the map. Mines and towns pay you every midnight; your soldiers are paid at the same moment. If you cannot pay, they leave."
    y2 <- para l (y1 + 4) "Click a sector with your squad, then a neighbouring one, then use the orders on the right. Train militia so captured ground can defend itself."
    y3 <- para l (y2 + 4) "Missile sites (SAM) make flying nearby much harder until you take them. Airfields allow airlifts."
    text c l (y3 + 8) "THE AIR" amber
    y4 <- para l (y3 + 19) "Winning the air assault knocks out a third of the garrison before you land and pays salvage. Being shot down hurts the squad. You can also skip it and march in."
    void $ para l (y4 + 4) "Arrows or WASD fly, Space fires, B drops a bomb, Shift slows. Or hold the mouse button. Shields return if you avoid fire."
    text c r 46 "THE GROUND" amber
    z1 <- para r 57 "Turn based. Every step, shot and stance costs action points (AP). Green tiles leave enough AP to shoot, yellow ones do not."
    z2 <- para r (z1 + 4) "Crates, sandbags, windows and walls next to a soldier give cover against fire from that side. Crouching makes low cover far better."
    z3 <- para r (z2 + 4) "Unspent AP let a soldier interrupt: they may fire when an enemy crosses their view. The enemy does the same."
    zipWithM_
      (\y s -> text c r y s 0xd8e4a8)
      [z3 + 6, z3 + 16 ..]
      [ "Click ground     move", "Click enemy      shoot", "Wheel or 1-4     aim longer (more AP)", "Z                head, body or legs"
      , "F                burst fire", "C                crouch or stand", "R                reload", "G                grenade"
      , "H                first aid", "Tab              next soldier", "Arrows, edges    look around", "Enter or E       end turn"
      ]
  orKey v (hit (vIn v) kEsc) 540 322 70 16 "BACK" True $ modify' $ \h -> h {gMode = gBack h}

-- | A little picture of what a sector holds.
icon :: Canvas -> Char -> Int -> Int -> IO ()
icon c k x y = case k of
  't' -> houses 0xb04830
  'H' -> houses 0x4080d0
  'm' -> do
    forM_ [0 .. 5] $ \n -> rect c (x - n) (y - 5 + n) (n * 2 + 1) 1 0x605850
    rect c (x - 2) (y - 2) 5 3 0x101010
    dot c (x + 4) y 0xffe040
    dot c (x - 4) y 0xffe040
  'a' -> do
    rect c (x - 11) (y - 3) 23 6 0x505050
    forM_ [0 .. 3] $ \n -> rect c (x - 9 + n * 6) y 3 1 0xffffff
  's' -> do
    rect c (x - 5) (y + 1) 11 3 0x505840
    forM_ [0 .. 2] $ \n -> line c (x - 4 + n * 3) y (x + n * 3) (y - 6) 0xf0f0f0
    dot c (x + 6) (y - 6) 0xff3020
  'C' -> do
    rect c (x - 9) (y - 5) 19 9 0xd8c8a0
    forM_ [0 .. 4] $ \n -> rect c (x - 9 + n * 4) (y - 8) 3 3 0xd8c8a0
    rect c (x - 2) (y - 1) 5 5 0x40302a
    line c x (y - 9) x (y - 15) 0xe0e0e0
    rect c (x + 1) (y - 15) 6 4 0xe02020
  _ -> pure ()
  where
    houses roof = forM_ [0 .. 2] $ \n -> do
      rect c (x - 9 + n * 6) (y - 2 + n `rem` 2 * 2) 5 5 0xe8dcc0
      rect c (x - 9 + n * 6) (y - 4 + n `rem` 2 * 2) 5 2 roof

-- The strategy map ------------------------------------------------------------

mapX, mapY :: Int
mapX = 6
mapY = 22

mapScreen :: View -> Screen ()
mapScreen v = do
  let c = vC v
      i = vIn v
      corner s = (mapX + s `rem` 8 * sectW, mapY + s `quot` 8 * sectH)
      box s inset col = let (x, y) = corner s in frame c (x + inset) (y + inset) (sectW - inset * 2) (sectH - inset * 2) col
  draw $ rect c 0 0 screenW screenH 0x10161c
  header v
  g0 <- get
  draw $ blit c (artMap (vArt v)) mapX mapY
  when (isNight (gHour g0)) $ draw $ rectMix c mapX mapY 416 276 0x081030 90
  let team = squad g0 (gSel g0)
      near = if null team then [] else neighbours (gSel g0)
  forM_ (filter ((/= '~') . sectorKind) sectors) $ \s -> do
    g <- get
    let (x, y) = corner s
        q = sector g s
        n = length (squad g s)
        corner' = textR c (x + sectW - 3) (y + sectH - 10)
    draw $ do
      rectMix c (x + 1) (y + 1) (sectW - 2) (sectH - 2) (if sOurs q then 0x30c050 else 0xc02818) 46
      box s 0 (if sOurs q then 0x4a8a50 else 0x7a3a30)
      icon c (sectorKind s) (x + 26) (y + 20)
      text c (x + 3) (y + 3) (gridName s) 0xe0e0d0
      if not (sOurs q)
        then corner' (if sSeen q then show (sFoes q) else "?") 0xff9080
        else when (sMilitia q > 0) $ corner' (show (sMilitia q)) 0x90c0ff
      when (n > 0) $ do
        disc c (x + 9) (y + sectH - 9) 7 6 0x183018
        disc c (x + 9) (y + sectH - 9) 6 5 0x60c040
        text c (x + 7) (y + sectH - 12) (show n) 0xffffff
      when (s `elem` near && even (gT g `quot` 16)) $ box s 2 0xffe070
    when (inside i x y sectW sectH) $ do
      draw $ box s 0 0xffffff
      when (iClick i) $ do
        sfx SfxClick
        modify' $ \h ->
          if (s `elem` near || canLift h (gSel h) s) && not (null team) && gPick h /= s
            then h {gPick = s}
            else h {gSel = s, gPick = -1}
  g <- get
  let sel = gSel g
      to = gPick g
      (bx, by) = corner sel
  draw $ do
    box sel 0 0xffffff
    box sel 1 0x80ff80
    when (to >= 0) $ do
      let (px, py) = corner to
      box to 0 0xffc040
      box to 1 0xffc040
      line c (bx + 26) (by + 23) (px + 26) (py + 23) 0xffe080
    -- log
    panel c mapX 300 416 56
    let notes = drop (Seq.length (gLog g) - 5) (toList (gLog g))
        latest = length notes
    forM_ (zip [1 ..] notes) $ \(n, s) -> text c (mapX + 6) (294 + n * 10) s (if n == latest then 0xffffff else dim)
  -- sector card
  let s = if to >= 0 then to else sel
      q = sector g s
      sam = samCover g s
      danger = "Air threat " ++ show (threat g s)
      x = 428
  draw $ do
    panel c x 22 206 90
    text c (x + 8) 28 (gridName s ++ "  " ++ sectorName s) amber
    text c (x + 8) 40 (kindName (sectorKind s)) pale
    textR c (x + 198) 40 (if sOurs q then "LIBERATED" else "OCCUPIED") (if sOurs q then 0x80ff80 else 0xff7060)
    when (sectorIncome s > 0) $ text c (x + 8) 54 ("Income " ++ money (sectorIncome s) ++ "/day") 0xa0ff90
    if sOurs q
      then text c (x + 8) 66 ("Militia " ++ show (sMilitia q) ++ "/8") 0x90c0ff
      else do
        text c (x + 8) 66 (if sSeen q then "Garrison about " ++ show (sFoes q) else "Garrison unknown") 0xff9080
        text c (x + 8) 78 (if sam > 0 then danger ++ " (SAM cover!)" else danger) (if sam > 0 then 0xffb040 else pale)
  if to >= 0
    then
      if to `elem` near
        then orKey v (hit i kEnter) (x + 8) 91 190 16 (if sOurs q then "MARCH HERE (3 HOURS)" else "ATTACK THIS SECTOR") True $ do
          modify' $ \h -> h {gPick = -1}
          campaign (march sel to)
          done
        else onButton v (x + 8) 91 190 16 "AIRLIFT $300 (1 HOUR)" (gCash g >= 300) $ campaign (airlift sel to) >> done
    else unless (null team) $ draw $ text c (x + 8) 95 "Pick a flashing sector to move." dim
  -- squad card
  draw $ do
    panel c x 116 206 126
    text c (x + 8) 121 (if null team then "NO SQUAD HERE" else "SQUAD HERE") amber
    forM_ (zip [133, 146 ..] team) $ \(y, m) -> do
      let d = merc g m
      text c (x + 8) y (nick m) 0xffffff
      text c (x + 52) y ('L' : show (mLvl d)) dim
      text c (x + 72) y (wName (weapon (mWpn d))) pale
      bar c (x + 156) (y + 1) 42 6 (mHp d) (mMaxHp d) (if mHp d * 2 < mMaxHp d then 0xe04030 else 0x50c040)
    when (null team && teamSize g == 0) $
      void $ wrapText c (x + 8) 136 190 "You have no soldiers. Hire some first: two or three are enough for the nearest sectors." 0xffb040
    -- orders
    panel c x 246 206 110
  let leave pick mode = modify' (\h -> h {gPick = pick, gMode = mode}) >> done
      left = x + 8
      right = x + 106
  orKey v (hit i (letter 'H')) left 252 92 18 "HIRE" True (leave 0 MHire)
  onButton v right 252 92 18 "ARMORY" (teamSize g > 0) (leave (-1) MArmory)
  onButton v left 273 92 18 "HANGAR" True (setMode MHangar)
  onButton v right 273 92 18 ("MILITIA " ++ money militiaCost) (canTrain g sel) $ campaign (train sel) >> done
  onButton v left 294 92 18 "REST 6 HOURS" True $ campaign (pass 6) >> done
  onButton v right 294 92 18 "REST 24 HOURS" True $ campaign (pass 24) >> done
  onButton v left 315 60 18 "SAVE" True $ do
    modify' $ \h -> h {gWantSave = True}
    say "Campaign saved."
    sfx SfxClick
  onButton v (x + 73) 315 60 18 "MANUAL" True (manual MMap)
  onButton v (x + 138) 315 60 18 "MENU" True $ modify' $ \h -> h {gWantSave = True, gMode = MTitle}
  let hull = pHull (gShip g)
  draw $ text c (x + 8) 341 ("Gunship hull " ++ show hull ++ "%") (if hull < 50 then 0xff8060 else dim)

backToMap :: Screen ()
backToMap = modify' $ \h -> h {gMode = MMap, gPick = -1}

-- Hiring and equipment --------------------------------------------------------

hireScreen :: View -> Screen ()
hireScreen v = do
  let c = vC v
      i = vIn v
  backdrop v
  header v
  g0 <- get
  draw $ do
    panel c 8 24 372 328
    text c 18 30 "SOLDIERS FOR HIRE" amber
    textR c 370 30 ("Team " ++ show (teamSize g0) ++ "/8") pale
  forM_ mercIds $ \m -> do
    g <- get
    let x = 16 + m `rem` 3 * 120
        y = 42 + m `quot` 3 * 76
        d = merc g m
        hot = inside i x y 116 72
        (status, col) = case mState d of
          Hired -> ("HIRED", 0x80ff80)
          Killed -> ("KILLED", 0xff5040)
          ForHire -> (money (pay m) ++ "/day", 0xa0ff90)
    draw $ do
      panel c x y 116 72
      if gPick g == m then frame c x y 116 72 0xffc040 else when hot (frame c x y 116 72 0xffffff)
      blit c (manSprite (vArt v) 0 (if mState d == Killed then Dead else Stand) 2) (x + 4) (y + 16)
      text c (x + 6) (y + 5) (nick m) 0xffffff
      textR c (x + 110) (y + 5) ('L' : show (mLvl d)) amber
      forM_ (zip [20, 30 ..] [("HP  ", mMaxHp d), ("AGI ", mAgi d), ("MRK ", mMrk d), ("MED ", mMed d)]) $ \(dy, (s, n)) ->
        text c (x + 44) (y + dy) (s ++ show n) pale
      text c (x + 6) (y + 61) status col
    when (hot && iClick i) $ do
      modify' $ \h -> h {gPick = m}
      sfx SfxClick
  g <- get
  let m = iclamp (gPick g) 0 (mercCount - 1)
      d = merc g m
      fee = pay m * 3
  draw $ do
    panel c 388 24 244 328
    text c 400 32 (dName (mercDef m)) amber
    text c 400 44 ("\"" ++ nick m ++ "\", level " ++ show (mLvl d)) pale
    y <- (+ 8) <$> wrapText c 400 62 222 (dBio (mercDef m)) 0xffffff
    forM_ (zip [y, y + 14 ..] [("Health", mMaxHp d), ("Agility", mAgi d), ("Marksman", mMrk d), ("Medical", mMed d)]) $ \(ry, (s, n)) -> do
      text c 400 ry s dim
      bar c 460 ry 130 8 n 100 0x60a0d0
      text c 596 ry (show n) 0xffffff
    text c 400 (y + 64) ("Weapon   " ++ wName (weapon (mWpn d))) pale
    text c 400 (y + 76) ("Kills    " ++ show (mKills d)) pale
    text c 400 (y + 92) ("First three days: " ++ money fee) 0xa0ff90
    text c 400 (y + 104) ("Then " ++ money (pay m) ++ " every midnight.") dim
  case mState d of
    ForHire -> onButton v 400 300 220 18 ("HIRE FOR " ++ money fee) (gCash g >= fee && teamSize g < 8) (void (hire m))
    Hired -> onButton v 400 300 220 18 "DISMISS" True (dismiss m)
    Killed -> pure ()
  orKey v (hit i kEsc) 400 326 220 18 "BACK TO MAP" True backToMap

armoryScreen :: View -> Screen ()
armoryScreen v = do
  let c = vC v
      i = vIn v
  backdrop v
  header v
  team <- gets $ \g -> [m | m <- mercIds, mState (merc g m) == Hired]
  when (null team) $ setMode MMap >> done
  modify' $ \g -> if gPick g `elem` team then g else g {gPick = head team}
  draw $ panel c 8 24 150 328 >> text c 18 30 "TEAM" amber
  forM_ (zip [42, 68 ..] team) $ \(y, m) -> do
    g <- get
    clicked <- draw $ tab c i 14 y 138 23 (nick m ++ " (" ++ gridName (mSec (merc g m)) ++ ")") (gPick g == m)
    when clicked $ put g {gPick = m}
  g0 <- get
  let m = gPick g0
      d = merc g0 m
      supply y name have most cost add = do
        g <- get
        draw $ text c 480 y (name ++ " " ++ show have ++ "/" ++ show most) 0xffffff
        onButton v 480 (y + 11) 142 15 ("BUY " ++ money cost) (gCash g >= cost && have < most) (buy cost (onMerc m add))
  draw $ do
    panel c 164 24 300 328
    text c 174 30 "WEAPONS" amber
    text c 268 30 "DMG RNG  AP MAG" dim
  forM_ [0 .. weaponCount - 1] $ \w -> do
    g <- get
    let y = 44 + w * 37
        q = weapon w
        stock = Seq.index (gGuns g) w
        inHand = mWpn d == w
    draw $ do
      rectMix c 170 y 288 34 (if inHand then 0x806020 else 0) 90
      text c 176 (y + 4) (wName q) 0xffffff
      forM_ [(268, wDmg q), (292, wRange q), (320, wAp q), (340, wMag q)] $ \(x, n) -> text c x (y + 4) (show n) pale
      text c 176 (y + 18) (if inHand then "In hand" else if wBurst q > 0 then "Burst " ++ show (wBurst q) else "Single shot") dim
      text c 268 (y + 18) ("Stock " ++ show stock) (if stock > 0 then 0x80ff80 else dim)
    onButton v 366 (y + 3) 88 13 ("BUY " ++ money (wPrice q)) (gCash g >= wPrice q) $
      buy (wPrice q) $ modify' $ \h -> h {gGuns = adjustS (+ 1) w (gGuns h)}
    ready <- gets ((> 0) . (`Seq.index` w) . gGuns)
    onButton v 366 (y + 18) 88 13 "EQUIP" (ready && not inHand) (equip m w)
  draw $ do
    panel c 470 24 162 328
    text c 480 30 (dName (mercDef m)) amber
    blit c (manSprite (vArt v) 0 Stand 2) 476 42
    text c 520 48 ("HP " ++ show (mHp d) ++ "/" ++ show (mMaxHp d)) pale
    text c 520 60 ("MRK " ++ show (mMrk d)) pale
    text c 520 72 ("Level " ++ show (mLvl d)) pale
    text c 480 94 "Weapon" dim
    text c 480 104 (wName (weapon (mWpn d))) 0xffffff
    text c 480 122 ("Body armor " ++ show (mArmor d) ++ "/4") 0xffffff
  cash <- gets gCash
  let plate = armorCost (mArmor d)
  when (mArmor d < 4) $
    onButton v 480 133 142 15 ("UPGRADE " ++ money plate) (cash >= plate) (buy plate (onMerc m (\q -> q {mArmor = mArmor q + 1})))
  supply 160 "Grenades" (mGren d) 4 120 (\q -> q {mGren = mGren q + 1})
  supply 198 "Medkits" (mKits d) 5 150 (\q -> q {mKits = mKits q + 1})
  draw $ void $ wrapText c 480 240 146 "Weapons dropped by the regime go into stock after a battle. Ammunition is always supplied." dim
  orKey v (hit i kEsc) 480 326 142 18 "BACK TO MAP" True backToMap

hangarScreen :: View -> Screen ()
hangarScreen v = do
  let c = vC v
      i = vIn v
  backdrop v
  header v
  p <- gets gShip
  let hull = ship (vArt v) SPlayer
      fix = (100 - pHull p) * 12
      -- a button that sells something for a price
      sell x y w h label on cost deliver = do
        cash <- gets gCash
        onButton v x y w h label (on && cash >= cost) (buy cost deliver)
  draw $ do
    panel c 8 24 200 328
    text c 18 30 "GUNSHIP ALBATROSS" amber
    forM_ [0 .. 107] $ \y -> forM_ [0 .. 101] $ \x -> do
      let q = at hull (x `quot` 3) (y `quot` 3)
      when (q /= 0) $ dot c (57 + x) (52 + y) (q .&. 0xffffff)
    text c 18 176 "Hull" dim
    bar c 70 176 126 8 (pHull p) 100 (if pHull p < 50 then 0xe04030 else 0xd08030)
    forM_ [(192, "Gun", gName (gun (pGun p))), (206, "Power", "Level " ++ show (pGunLv p)), (220, "Pods", podName (pPod p)), (234, "Bombs", show (pBombs p) ++ "/5")] $
      \(y, s, val) -> text c 18 y s dim >> text c 70 y val 0xffffff
  sell 18 254 180 18 (if fix > 0 then "REPAIR HULL " ++ money fix else "HULL IS SOUND") (fix > 0) fix $ onShip (\q -> q {pHull = 100})
  sell 18 276 180 18 "BUY BOMB $350" (pBombs p < 5) 350 $ onShip (\q -> q {pBombs = pBombs q + 1})
  orKey v (hit i kEsc) 18 326 180 18 "BACK TO MAP" True (setMode MMap)
  draw $ panel c 216 24 206 328 >> text c 226 30 "FRONT GUN" amber
  let shelf y name note fitted price set = do
        draw $ do
          rectMix c 222 y 194 29 (if fitted then 0x806020 else 0) 90
          text c 228 (y + 4) name 0xffffff
          text c 228 (y + 16) note dim
        if fitted
          then draw $ textR c 410 (y + 10) "FITTED" 0x80ff80
          else sell 338 (y + 6) 74 16 (if price == 0 then "FIT FREE" else "FIT " ++ money price) True price (onShip set)
  forM_ [0 .. 4] $ \k -> shelf (42 + k * 32) (gName (gun k)) (gNote (gun k)) (pGun p == k) (gPrice (gun k)) (\q -> q {pGun = k})
  draw $ text c 226 208 "SIDEKICKS" amber
  forM_ [1 .. 3] $ \k -> do
    let (name, note, price) = podDef k
    shelf (220 + (k - 1) * 32) name note (pPod p == k) price (\q -> q {pPod = k})
  draw $ panel c 430 24 202 328 >> text c 440 30 "SYSTEMS" amber
  forM_
    (zip [0 ..]
      [ ("Gun power", "More and stronger shots", pGunLv p, \q -> q {pGunLv = pGunLv q + 1})
      , ("Shield", "Absorbs more, returns fast", pShield p, \q -> q {pShield = pShield q + 1})
      , ("Generator", "Keeps heavy guns firing", pGen p, \q -> q {pGen = pGen q + 1})
      , ("Armor plate", "Hull strength", pArmor p, \q -> q {pArmor = pArmor q + 1})
      ])
    $ \(k, (name, note, lv, raise)) -> do
      let y = 44 + k * 60
          cost = upCost k lv
      draw $ do
        text c 440 y name 0xffffff
        forM_ [0 .. 4] $ \n -> rect c (530 + n * 18) y 15 7 (if n < lv then 0xffb030 else 0x202830)
        text c 440 (y + 12) note dim
      if lv < 5
        then sell 440 (y + 24) 182 16 ("UPGRADE " ++ money cost) True cost (onShip raise)
        else draw $ text c 440 (y + 28) "MAXIMUM" 0x80ff80
  draw $ void $ wrapText c 440 290 186 "The hull also mends itself slowly while the clock runs. Fitting a gun replaces the old one." dim

-- Missions --------------------------------------------------------------------

briefScreen :: View -> Screen ()
briefScreen v = do
  backdrop v
  g <- get
  let c = vC v
      i = vIn v
      art = vArt v
      o = gOp g
      s = oSec o
      name = sectorName s
      kind = oKind o
      team = length (squad g (if kind == Assault then oFrom o else s))
      known = sSeen (sector g s) || kind == Defence
      danger = show (threat g s)
      fit = pHull (gShip g) >= 25
      flyLabel l = if fit then l else "GUNSHIP TOO DAMAGED"
      para y str = draw $ void $ wrapText c 120 y 400 str pale
      goKey = hit i kEnter
  draw $ do
    panel c 90 40 460 280
    bigC c 320 54 (case kind of Assault -> "ASSAULT"; Defence -> "UNDER ATTACK"; AirRaid -> "AIR RAID") 4 0xffe0a0 0xc04018
    textC c 320 94 (gridName s ++ "  " ++ name ++ "  -  " ++ kindName (sectorKind s) ++ "  -  " ++ clock (gHour g) ++ (if isNight (gHour g) then " (night)" else "")) 0xffffff
    if kind == AirRaid
      then blitC c (ship art SBomber) 320 132 0 0
      else do
        forM_ [0 .. team - 1] $ \n -> blit c (manSprite art 0 Stand 0) (120 + n * 26) 112
        text c 120 152 (show team ++ " soldiers") 0x90ff90
        forM_ [0 .. min (if known then oFoes o else 3) 9 - 1] $ \n -> blit c (manSprite art 1 Stand 4) (486 - n * 20) 112
        textR c 520 152 (if known then "about " ++ show (oFoes o) ++ " hostiles" else "strength unknown") 0xff9080
  case kind of
    Assault -> do
      para 172 ("AIR ASSAULT: fly the gunship through the defences first (air threat " ++ danger ++ "). Win and a third of the garrison is gone before you land. Get shot down and the squad starts wounded.")
      para 216 "GROUND ASSAULT: march in on foot against the full garrison. No flying, no salvage."
      orKey v (fit && goKey) 120 250 192 22 (flyLabel "AIR ASSAULT") fit $ do
        modify' $ \h -> h {gOp = o {oByAir = True}}
        campaign startAir
        done
      onButton v 328 250 192 22 "GROUND ASSAULT" True $ campaign startGround >> done
      orKey v (hit i kEsc) 224 284 192 20 "CALL IT OFF" True (setMode MMap)
    Defence -> do
      para 176 ("Regime troops are moving on " ++ name ++ ". " ++ show (sMilitia (sector g s)) ++ " militia are dug in beside your squad. Lose here and the sector falls.")
      orKey v goKey 120 250 192 22 "DEFEND" True $ campaign startGround >> done
      onButton v 328 250 192 22 "PULL OUT" True (campaign abandon)
    AirRaid -> do
      para 176 ("Bombers are inbound for " ++ name ++ ". Take the gunship up and break the raid (air threat " ++ danger ++ "), or lose two days of income there and part of the militia.")
      orKey v (fit && goKey) 120 250 192 22 (flyLabel "INTERCEPT") fit $ campaign startAir >> done
      onButton v 328 250 192 22 "LET THEM COME" True $ do
        modify' $ \h -> h {gReport = Seq.empty}
        campaign raidDamage
        setMode MMap

reportScreen :: View -> Screen ()
reportScreen v = do
  backdrop v
  g <- get
  let c = vC v
  draw $ do
    panel c 120 40 400 280
    bigC c 320 54 (gTitle g) 3 0xffffff 0xc08030
    zipWithM_ (\y s -> text c 146 y s pale) [92, 105 ..] (toList (gReport g))
  orKey v (hit (vIn v) kEnter) 240 292 160 18 "CONTINUE" True (campaign afterReport)

endScreen :: View -> Bool -> Screen ()
endScreen v won = do
  backdrop v
  g <- get
  let c = vC v
      pick a b = if won then a else b
  draw $ do
    -- fireworks
    when won $ forM_ [0 .. 4] $ \k -> do
      let q = gT g + k * 37
          r = q `rem` 90
          h row m = fromIntegral (hash2 (q `quot` 90) k row `rem` m) + 20
      glow c (h 1 600) (h 2 160) (min r 46) (shade ([0xff6040, 0x60ff70, 0x60a0ff] !! (k `rem` 3)) (max 0 (256 - r * 3)))
    bigC c 320 70 (pick "MERIDIA IS FREE" "CAMPAIGN LOST") 5 (pick 0xfff0b0 0xd0d0d0) (pick 0x40a040 0x801810)
    panel c 170 140 300 130
    void $ wrapText c 186 152 270 (pick "The Citadel has fallen and the dictator left on a very small boat. The island belongs to the people who live on it." "There is nobody left to fight and nothing left to pay them with. The regime sends its regards.") pale
    zipWithM_
      (\y (s, n) -> text c 186 y (s ++ show n) 0xffffff)
      [200, 212 ..]
      [("Days in the field  ", day (gHour g)), ("Battles fought     ", gBattles g), ("Enemies defeated   ", gKills g), ("Sectors held       ", held g)]
  orKey v (hit (vIn v) kEnter) 240 290 160 18 "MAIN MENU" True (setMode MTitle)

airScreen :: View -> Screen ()
airScreen v = do
  modify' $ \g ->
    let a = execState (stepAir (vIn v)) (gAir g) {aRng = gRng g, aSnd = gSnd g}
     in g {gAir = a {aSnd = Seq.empty}, gRng = aRng a, gSnd = aSnd a}
  g <- get
  let a = gAir g
  unless (gBlind g) $ draw $ drawAir a (vArt v) (vC v) (gT g)
  when ((aPhase a == Won && aT a > 170) || (aPhase a == Lost && aT a > 130)) $ campaign finishAir

-- | The ground battle with its command bar.
groundScreen :: View -> Screen ()
groundScreen v = do
  let c = vC v
      i = vIn v
      art = vArt v
  onTac (inputTac i >> stepTac)
  g <- get
  let t = gTac g
      here = oSec (gOp g)
  draw $ do
    unless (gBlind g) $ drawTac t art c i (gT g)
    panel c 0 0 screenW 14
    text c 6 4 (gridName here ++ " " ++ sectorName here) amber
    text c 160 4 (if tCombat t then "Round " ++ show (tRound t) else "Free movement") pale
    when (tMsgT t > 0) $ textC c 400 4 (tMsg t) 0xffffff
    textR c 634 4 ("Hostiles " ++ show (foesLeft t)) 0xff9080
    panel c 0 298 screenW 62
  forM_ (zip [4, 50 ..] [(k, u) | (k, u) <- zip [0 ..] (unitList t), uTeam u == Mercs]) $ \(x, (k, u)) -> do
    sel <- gets (tSel . gTac)
    let on = sel == k
    draw $ do
      rect c x 302 44 54 (if on then 0x4a4a20 else 0x141c22)
      frame c x 302 44 54 (if on then 0xffd050 else 0x33424e)
      blit (clip c (x + 1) 303 42 30) (manSprite art 0 (if uAlive u then Stand else Dead) 1) (x + 4) 306
      text c (x + 3) 334 (nick (uMerc u)) (if uAlive u then 0xffffff else 0xa04030)
      bar c (x + 3) 344 38 5 (uHp u) (uMaxHp u) (if uHp u * 2 < uMaxHp u then 0xe04030 else 0x50c040)
      bar c (x + 3) 350 38 4 (uAp u) (maxAp u) 0x4090e0
    when (inside i x 302 44 54 && iClick i && uAlive u && tTurn t == Mercs) $ onTac (selectUnit k)
  sel <- gets (tSel . gTac)
  when (sel >= 0) $ commands v sel
  after <- gets gTac
  when (tDone after /= Fighting && tDoneT after > 110) $ campaign finishGround

commands :: View -> Int -> Screen ()
commands v k = do
  g <- get
  let c = vC v
      i = vIn v
      t = gTac g
      u = unit t k
      w = weapon (uWpn u)
      x = 376
      on = tTurn t == Mercs && tDone t == Fighting && tMover t < 0 && tWait t == 0
      cmd dx y wide label able act = onButton v (x + dx) y wide 14 label (on && able) (onTac act)
      toggle dx label act = do
        clicked <- draw $ tab c i (x + dx) 328 62 14 label (tAct t == act)
        when (clicked && on) $ onTac (armAct act)
  draw $ do
    text c x 302 (wName w ++ "  " ++ show (uAmmo u) ++ "/" ++ show (wMag w)) (if uAmmo u == 0 then 0xff5040 else 0xffffff)
    textR c 634 302 ("AP " ++ show (uAp u) ++ "  HP " ++ show (uHp u)) 0x90c0ff
  cmd 0 313 50 ("AIM +" ++ show (tAim t)) True $ modify' $ \s -> s {tAim = (tAim s + 1) `rem` 4}
  cmd 52 313 50 (["BODY", "HEAD", "LEGS"] !! tZone t) True $ modify' $ \s -> s {tZone = (tZone s + 1) `rem` 3}
  cmd 104 313 50 (if tBurst t then "BURST" else "SINGLE") (wBurst w > 0) $ modify' $ \s -> s {tBurst = not (tBurst s)}
  cmd 156 313 50 (if uCrouch u then "STAND" else "CROUCH") True (stance k)
  cmd 208 313 50 "RELOAD" (uAmmo u < wMag w) (void (reload k))
  toggle 0 ("GRENADE " ++ show (uGren u)) Grenade
  toggle 64 ("AID " ++ show (uKits u)) FirstAid
  cmd 128 328 64 "NEXT" True nextMerc
  onButton v (x + 194) 328 64 14 "RETREAT" (on && not (oKind (gOp g) == Defence && oSec (gOp g) == home)) (campaign retreat)
  cmd 0 343 258 (if tCombat t then "END TURN" else "NO CONTACT - EXPLORE") (tCombat t) endTurn
