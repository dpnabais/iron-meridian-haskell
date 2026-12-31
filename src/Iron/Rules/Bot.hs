-- | An automatic player for soak tests: it runs whole campaigns through the real rules.
module Iron.Rules.Bot (botStep) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Array.Unboxed
import Data.Foldable
import qualified Data.Sequence as Seq
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Draw.Art (ShipSprite (STurret))
import Iron.Rules.Air
import Iron.Rules.Data
import Iron.Rules.Game
import Iron.Rules.Input
import Iron.Rules.Tac
import Iron.Rules.Types

-- | Acts on the campaign directly, and returns the input it would press this frame.
botStep :: Input -> Campaign Input
botStep i = do
  modify' $ \g -> g {gBotWait = gBotWait g + 1}
  g <- get
  case gMode g of
    MAir -> pure (fly (gAir g))
    MGround -> i <$ fight
    _ -> do
      when (gBotWait g >= 20) $ do
        put g {gBotWait = 0}
        menus (gMode g)
      pure i

menus :: Mode -> Campaign ()
menus mode = case mode of
  MWon -> stop
  MLost -> stop
  MTitle -> gets gBot >>= \b -> startCampaign (b - 1)
  MReport -> afterReport
  MBrief -> do
    g <- get
    let airworthy = pHull (gShip g) >= 25
    case oKind (gOp g) of
      Defence -> startGround
      _ | airworthy -> startAir
      Assault -> startGround
      AirRaid -> raidDamage >> setMode MMap
  MMap -> plan
  _ -> setMode MMap
  where
    stop = modify' $ \g -> g {gQuit = True}

plan :: Campaign ()
plan = do
  -- hire while it is affordable
  forM_ mercIds $ \m -> do
    g <- get
    when (teamSize g < 6 && mState (merc g m) == ForHire && (gCash g > pay m * 6 || teamSize g == 0)) $ void (hire m)
  let upgrade kind limit level raise = do
        g <- get
        when (gCash g > limit && level (gShip g) < 5) $ buy (upCost kind (level (gShip g))) (onShip raise)
  upgrade 0 4000 pGunLv (\p -> p {pGunLv = pGunLv p + 1})
  upgrade 3 5000 pArmor (\p -> p {pArmor = pArmor p + 1})
  upgrade 1 5000 pShield (\p -> p {pShield = pShield p + 1})
  forM_ mercIds $ \m -> do
    working <- gets ((== Hired) . mState . (`merc` m))
    when working $ do
      g <- get
      let worn = mArmor (merc g m)
      when (gCash g > 4000 && worn < 3) $ buy (armorCost worn) (onMerc m (\q -> q {mArmor = mArmor q + 1}))
      forM_ [0 .. weaponCount - 1] $ \w -> do
        h <- get
        when (Seq.index (gGuns h) w > 0 && w > mWpn (merc h m)) $ equip m w
  -- gather, rest, then strike the weakest neighbour closest to the capital
  g <- get
  let team = [m | m <- toList (gMercs g), mState m == Hired]
      farthest a m = if maybe True (\s -> distHome (mSec m) > distHome s) a then Just (mSec m) else a
  case foldl' farthest Nothing team of
    Nothing -> pass 12
    Just at' -> do
      modify' $ \h -> h {gMercs = mapS (\m -> if mState m == Hired then m {mSec = at'} else m) (gMercs h)}
      h <- get
      if any (\m -> mHp m * 10 < mMaxHp m * 8) team || pHull (gShip h) < 70
        then if canTrain h at' && gCash h > 2500 then train at' else pass 6
        else do
          scored <- forM (neighbours at') $ \n -> do
            r <- state $ \s -> let (x, r) = belowR 12 (gRng s) in (x, s {gRng = r})
            let d = abs (n `rem` 8 - capital `rem` 8) + abs (n `quot` 8 - capital `quot` 8)
            pure (0 - d * 10 + r - (if sOurs (sector h n) then 8 else 0), n)
          march at' (snd (foldl' (\b s -> if fst s > fst b then s else b) (-9999, -1) scored))

-- | Scores nine candidate moves by how close bullets and foes will come.
fly :: Air -> Input
fly a = inputFromKeys (listArray (0, 63) (map key [0 .. 63]))
  where
    key k
      | k == kLeft = fromEnum (bx < 0)
      | k == kRight = fromEnum (bx > 0)
      | k == kUp = fromEnum (by < 0)
      | k == kDown = fromEnum (by > 0)
      | k == kSpace = 1
      | k == letter 'B' && aHull a * 3 < aMaxHull a && aBombs a > 0 && aT a `rem` 200 == 0 = 3
      | otherwise = 0
    goal = foldl' (\g f -> if fY f > 0 && fY f < aY a - 30 then fX f else g) 224 (aFoes a)
    (_, (bx, by)) = foldl' (\b s -> if fst s > fst b then s else b) (-1.0e9, (0, 0)) [(score dx dy, (dx, dy)) | dy <- [-1, 0, 1], dx <- [-1, 0, 1]]
    score :: Int -> Int -> Float
    score dx dy = crowd (foldl' shots open (aTheirs a))
      where
        x = min (max (aX a + i2f dx * 22) 20) 428
        y = min (max (aY a + i2f dy * 18) 200) 330
        open = 0 - abs (x - goal) * 0.25 - abs (y - 296) * 0.2
        shots q s = foldl' (\p t -> if abs (hX s + hVx s * t - x) < 18 && abs (hY s + hVy s * t - y) < 20 then p - 120 else p) q [4, 9, 15]
        crowd q = foldl' (\p f -> if abs (fX f - x) < fR f + 24 && abs (fY f - y) < 50 && fK f /= STurret then p - 90 else p) q (aFoes a)

fight :: Campaign ()
fight = do
  g <- get
  let t = gTac g
  when (tTurn t == Mercs && tDone t == Fighting && tMover t < 0 && tWait t <= 0 && tSel t >= 0) $
    if gBotWait g > 40000
      then put g {gBotWait = 0} >> retreat
      else onTac botAct
