-- | The campaign: money, sectors, the clock, the regime's moves, and how battles start and end.
module Iron.Rules.Game
  ( Game (..), Mode (..), Campaign
  , newGame, startCampaign, newMerc, distHome, say, sfx, day, isNight
  , squad, merc, sector, onMerc, onSector, onShip, onTac, teamSize, payroll, income, held, samCover, threat
  , pass, march, canLift, airlift, militiaCost, canTrain, train, hire, dismiss, buy, spare, stock, upgradeCost, armorCost, equip
  , startAir, finishAir, raidDamage, startGround, terrainSeed, finishGround, afterReport, abandon, retreat, setMode
  ) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Foldable
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Word
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Rules.Air
import Iron.Rules.Data
import Iron.Rules.Tac
import Iron.Rules.Types

data Mode = MTitle | MMap | MHangar | MArmory | MHire | MBrief | MAir | MGround | MReport | MLost | MWon | MHelp
  deriving (Eq, Enum, Show)

data Game = Game
  { gMode :: Mode
  , gBack :: Mode -- ^ where the manual returns to
  , gRng :: Rng
  , gT :: Int
  , gCash :: Int
  , gHour :: Int -- ^ hours since landing
  , gLevel :: Difficulty
  , gMercs :: Seq Merc
  , gSect :: Seq Sector
  , gShip :: Ship
  , gGuns :: Seq Int -- ^ how many of each weapon are spare, in the order of 'Weapon'
  , gOp :: Op
  , gSel :: SectorId -- ^ the sector the player has selected
  , gPick :: Maybe SectorId -- ^ where the selected squad might go next
  , gFile :: MercId -- ^ whose file is open in the hiring office or the armory
  , gLog, gReport :: Seq String
  , gTitle :: String
  , gAir :: Air
  , gTac :: Tac
  , gSnd :: Seq Sfx
  , gKills, gBattles :: Int
  , gHasSave, gWantSave, gWantLoad, gQuit :: Bool
  , gBot :: Maybe Difficulty -- ^ set when an automatic player runs the campaign
  , gBotWait :: Int
  , gBlind :: Bool -- ^ skips drawing battles during fast playtests
  }

type Campaign = State Game

newMerc :: MercId -> Merc
newMerc i =
  Merc
    { mState = ForHire, mSec = home, mHp = dHp d, mMaxHp = dHp d, mAgi = dAgi d, mMrk = dMrk d, mMed = dMed d, mLvl = dLvl d, mXp = 0
    , mWpn = dWpn d, mArmor = if dLvl d > 3 then 1 else 0, mGren = 1, mKits = if dMed d > 60 then 3 else 1, mKills = 0
    }
  where
    d = mercDef i

-- | How many steps a sector is from the beachhead.
distHome :: SectorId -> Int
distHome s = abs (x - hx) + abs (y - hy)
  where
    (x, y) = sectorXY s
    (hx, hy) = sectorXY home

newGame :: Word32 -> Game
newGame seed =
  Game
    { gMode = MTitle, gBack = MMap, gRng = newRng seed, gT = 0, gCash = 0, gHour = 0, gLevel = Normal, gMercs = Seq.empty, gSect = Seq.empty
    , gShip = newShip, gGuns = noSpares, gOp = Op home home Assault 0 False, gSel = home, gPick = Nothing, gFile = MercId 0, gLog = Seq.empty
    , gReport = Seq.empty, gTitle = "", gAir = newAir, gTac = newTac, gSnd = Seq.empty, gKills = 0, gBattles = 0, gHasSave = False
    , gWantSave = False, gWantLoad = False, gQuit = False, gBot = Nothing, gBotWait = 0, gBlind = False
    }

-- Helpers ---------------------------------------------------------------------

draw' :: (Rng -> (a, Rng)) -> State Game a
draw' f = state $ \g -> let (v, r) = f (gRng g) in (v, g {gRng = r})

chance' :: Int -> Campaign Bool
chance' = draw' . chanceR

pick' :: Seq a -> Campaign a
pick' v = Seq.index v <$> draw' (belowR (Seq.length v))

merc :: Game -> MercId -> Merc
merc g (MercId i) = Seq.index (gMercs g) i

sector :: Game -> SectorId -> Sector
sector g (SectorId s) = Seq.index (gSect g) s

onMerc :: MonadState Game m => MercId -> (Merc -> Merc) -> m ()
onMerc (MercId i) f = modify' $ \g -> g {gMercs = adjustS f i (gMercs g)}

onSector :: SectorId -> (Sector -> Sector) -> Campaign ()
onSector (SectorId s) f = modify' $ \g -> g {gSect = adjustS f s (gSect g)}

onShip :: MonadState Game m => (Ship -> Ship) -> m ()
onShip f = modify' $ \g -> g {gShip = f (gShip g)}

-- | Runs a ground-battle action inside the campaign.
onTac :: MonadState Game m => Battle a -> m a
onTac m = state $ \g -> let (v, t) = runState m (gTac g) in (v, g {gTac = t})

setMode :: MonadState Game m => Mode -> m ()
setMode m = modify' $ \g -> g {gMode = m}

say :: MonadState Game m => String -> m ()
say s = modify' $ \g -> let l = gLog g |> s in g {gLog = Seq.drop (Seq.length l - 7) l}

report :: String -> Campaign ()
report s = modify' $ \g -> g {gReport = gReport g |> s}

sfx :: MonadState Game m => Sfx -> m ()
sfx k = modify' $ \g -> if Seq.length (gSnd g) < 8 then g {gSnd = gSnd g |> k} else g

-- | Puts a group of mercs in a sector.
moveTo :: SectorId -> [MercId] -> Campaign ()
moveTo s = mapM_ (`onMerc` (\m -> m {mSec = s}))

day :: Int -> Int
day h = h `quot` 24 + 1

isNight :: Int -> Bool
isNight h = h `rem` 24 < 6 || h `rem` 24 >= 20

-- | Living hired mercs in a sector.
squad :: Game -> SectorId -> [MercId]
squad g s = [i | (i, m) <- hired g, mSec m == s]

hired :: Game -> [(MercId, Merc)]
hired g = [(i, m) | (i, m) <- zip mercIds (toList (gMercs g)), mState m == Hired]

teamSize, payroll, income, held :: Game -> Int
teamSize = length . hired
payroll g = sum [pay i | (i, _) <- hired g]
income g = sum [sectorIncome s | (s, q) <- zip sectors (toList (gSect g)), sOurs q]
held = length . filter sOurs . toList . gSect

-- | Enemy missile sites in a sector or beside it.
samCover :: Game -> SectorId -> Int
samCover g s = length [k | k <- sectors, sectorKind k == MissileSite, not (sOurs (sector g k)), near (sectorXY k)]
  where
    (x, y) = sectorXY s
    near (i, j) = abs (i - x) <= 1 && abs (j - y) <= 1

-- | The difficulty as a number: 0, 1 or 2.
hardness :: Game -> Int
hardness = fromEnum . gLevel

-- | How dangerous a sector is to fly over, from 0 to 14.
threat :: Game -> SectorId -> Int
threat g s = iclamp (distHome s `quot` 2 + hardness g * 3 `quot` 2 + samCover g s * 2 + day (gHour g) `quot` 10) 0 14

-- The campaign ----------------------------------------------------------------

-- | A fresh campaign.
startCampaign :: MonadState Game m => Difficulty -> m ()
startCampaign level = do
  state $ \g -> ((), execState begin g)
  where
    hard = fromEnum level
    begin = do
      sect <- forM sectors $ \s -> do
        extra <- draw' (belowR 2)
        let k = sectorKind s
            d = distHome s
            base
              | d <= 1 = 3
              | k == Capital = 10 + hard * 3
              | otherwise = 3 + d `quot` 2 + hard + (if k == MissileSite || k == Airfield then 2 else 0) + (if k == Town || k == Mine then 1 else 0)
        pure Sector {sOurs = k == Beachhead, sFoes = if k == Sea || k == Beachhead then 0 else base + extra, sMilitia = if k == Beachhead then 4 else 0, sSeen = d <= 1}
      modify' $ \g ->
        g
          { gLevel = level, gCash = 7000 - hard * 1500, gHour = 8, gMercs = Seq.fromList (map newMerc mercIds), gSect = Seq.fromList sect
          , gShip = newShip, gGuns = noSpares, gSel = home, gPick = Nothing, gKills = 0, gBattles = 0, gLog = Seq.empty, gMode = MMap
          }
      say "The gunship is on the beach. Hire a team and take the island back."

-- | Shares xp and raises levels.
giveXp :: MercId -> Int -> Campaign ()
giveXp i n = onMerc i (\m -> m {mXp = mXp m + n}) >> levels
  where
    levels = do
      m <- gets (`merc` i)
      let need = 60 + mLvl m * 45
      when (mLvl m < 9 && mXp m >= need) $ do
        onMerc i $ \_ ->
          m {mXp = mXp m - need, mLvl = mLvl m + 1, mMrk = min (mMrk m + 3) 99, mAgi = min (mAgi m + 2) 99, mMaxHp = min (mMaxHp m + 3) 120}
        report (nick i ++ " is now level " ++ show (mLvl m + 1) ++ ".")
        levels

-- | Resolves a fight nobody plays: the militia left standing, none when the defenders lose.
autoDefend :: Int -> Int -> Campaign Int
autoDefend a d
  | a > 0 && d > 0 = chance' 54 >>= \win -> if win then autoDefend (a - 1) d else autoDefend a (d - 1)
  | otherwise = pure d

-- | Advances the clock an hour at a time; stops early when a battle needs the player.
pass :: Int -> Campaign ()
pass hours = when (hours > 0) $ do
  modify' $ \g -> g {gHour = gHour g + 1}
  hourly
  h <- gets gHour
  when (h `rem` 24 == 0) daily
  mode <- gets gMode
  unless (mode == MBrief || mode == MLost) $ pass (hours - 1)

hourly :: Campaign ()
hourly = do
  h <- gets gHour
  when (even h) $ do
    modify' $ \g ->
      let doctor s = maximum (0 : [mMed o | (_, o) <- hired g, mSec o == s])
          mend m
            | mState m == Hired && mHp m < mMaxHp m = m {mHp = min (mMaxHp m) (mHp m + 1 + doctor (mSec m) `quot` 25 + (if sOurs (sector g (mSec m)) then 1 else 0))}
            | otherwise = m
       in g {gMercs = mapS mend (gMercs g)}
    onShip $ \p -> if pHull p < 100 then p {pHull = pHull p + 1} else p
  when (h `rem` 12 == 6) enemyTurn

daily :: Campaign ()
daily = do
  g <- get
  let due = payroll g
      inc = income g
  put g {gCash = gCash g + inc - due}
  say ("Day " ++ show (day (gHour g)) ++ ": income +$" ++ show inc ++ ", payroll -$" ++ show due ++ ".")
  broke <- gets ((< 0) . gCash)
  when broke $ do
    -- the most expensive soldier leaves first
    let dearest = foldl' (\b (i, _) -> if maybe True (\j -> pay i > pay j) b then Just i else b) Nothing (hired g)
    forM_ dearest $ \i -> do
      onMerc i $ \m -> m {mState = ForHire, mSec = home}
      say (nick i ++ " was not paid and has walked out.")
    modify' $ \s -> s {gCash = 0}
  grows <- chance' 40
  when grows $ forM_ sectors $ \s -> do
    q <- gets (`sector` s)
    when (not (sOurs q) && sectorKind s /= Sea && sFoes q < 9) $ do
      more <- chance' 18
      when more $ onSector s $ \r -> r {sFoes = sFoes r + 1}
  onSector capital $ \q -> if sOurs q then q else q {sFoes = max (sFoes q) (min (sFoes q + 3) (10 + hardness g * 3))}
  checkLost

checkLost :: Campaign ()
checkLost = do
  g <- get
  when (teamSize g == 0) $ do
    let cheapest = minimum (999999 : [pay i * 3 | i <- mercIds, mState (merc g i) == ForHire])
    when (held g == 0 || (gCash g < cheapest && income g == 0)) $ setMode MLost

brief :: Op -> Campaign ()
brief o = modify' (\g -> g {gOp = o, gMode = MBrief}) >> sfx SfxAlarm

-- | The regime's move: raid from the air or counter-attack.
enemyTurn :: Campaign ()
enemyTurn = do
  g <- get
  let today = day (gHour g)
      odds = 8 + held g * 2 + hardness g * 7 + min (today `quot` 2) 8
      prizes = Seq.fromList [s | s <- sectors, sOurs (sector g s), sectorIncome s >= 700]
      fronts = Seq.fromList [(s, n) | s <- sectors, sOurs (sector g s), s /= home, n <- neighbours s, not (sOurs (sector g n)), sFoes (sector g n) > 3]
  moves <- if today < 4 - hardness g then pure False else chance' odds
  when moves $ do
    raids <- chance' 30
    if raids && not (Seq.null prizes)
      then pick' prizes >>= \s -> brief (Op s s AirRaid 0 True)
      else unless (Seq.null fronts) $ do
        (s, n) <- pick' fronts
        let force = min (sFoes (sector g n) - 1) (3 + hardness g + today `quot` 5)
            militia = sMilitia (sector g s)
        -- the Citadel sends conscripts and keeps its own guard
        when (n /= capital) $ onSector n $ \q -> q {sFoes = sFoes q - force}
        if not (null (squad g s))
          then brief (Op s n Defence force False)
          else do
            left <- autoDefend force militia
            onSector s $ \q -> q {sMilitia = left}
            if left > 0
              then say ("Militia threw back an attack on " ++ sectorName s ++ ". " ++ show left ++ " still standing.")
              else do
                onSector s $ \q -> q {sOurs = False, sFoes = max 2 (force - militia `quot` 2)}
                say (sectorName s ++ " has fallen to the regime!")
                sfx SfxAlarm

-- | Marches a squad to an adjacent sector. Enemy ground opens the briefing instead.
march :: SectorId -> SectorId -> Campaign ()
march from to = do
  g <- get
  if sOurs (sector g to)
    then do
      moveTo to (squad g from)
      modify' $ \s -> s {gSel = to}
      pass 3
    else put g {gOp = Op to from Assault (sFoes (sector g to)) False, gMode = MBrief}

-- | Whether an airlift runs between two sectors: friendly airfields and the beachhead.
canLift :: Game -> SectorId -> SectorId -> Bool
canLift g a b = a /= b && all (\s -> sOurs (sector g s) && sectorKind s `elem` [Airfield, Beachhead]) [a, b]

airlift :: SectorId -> SectorId -> Campaign ()
airlift from to = do
  g <- get
  put g {gCash = gCash g - 300, gSel = to, gPick = Nothing}
  moveTo to (squad g from)
  pass 1

capture :: SectorId -> Campaign ()
capture s = do
  onSector s $ \q -> q {sOurs = True, sFoes = 0, sMilitia = 0}
  forM_ (s : neighbours s) $ \n -> onSector n $ \q -> q {sSeen = True}

militiaCost :: Int
militiaCost = 400

canTrain :: Game -> SectorId -> Bool
canTrain g s = sOurs q && sMilitia q < 8 && not (null (squad g s)) && gCash g >= militiaCost
  where
    q = sector g s

train :: SectorId -> Campaign ()
train s = do
  g <- get
  when (canTrain g s) $ do
    put g {gCash = gCash g - militiaCost}
    onSector s $ \q -> q {sMilitia = sMilitia q + 2}
    say ("Two militia trained at " ++ sectorName s ++ ".")
    pass 6

-- | Hiring takes three days' pay up front.
hire :: MonadState Game m => MercId -> m Bool
hire i = do
  g <- get
  let fee = pay i * 3
  if mState (merc g i) /= ForHire || gCash g < fee || teamSize g >= 8
    then pure False
    else do
      put g {gCash = gCash g - fee}
      onMerc i $ \m -> m {mState = Hired, mSec = home}
      sfx SfxCash
      say (nick i ++ " has landed at the beachhead.")
      pure True

dismiss :: MonadState Game m => MercId -> m ()
dismiss i = do
  onMerc i $ \m -> m {mState = ForHire, mSec = home}
  say (nick i ++ " has left the team.")

-- Shop ------------------------------------------------------------------------

-- | The price of raising part of the gunship from a level to the next one.
upgradeCost :: System -> Int -> Int
upgradeCost k lv = lv * case k of
  GunPower -> 900
  Shielding -> 1000
  Generator -> 1100
  Plating -> 1200

armorCost :: Int -> Int
armorCost a = 700 + a * 900

-- | Pays a price if there is enough cash, then takes delivery.
buy :: MonadState Game m => Int -> m () -> m ()
buy price deliver = do
  g <- get
  when (gCash g >= price) $ do
    put g {gCash = gCash g - price}
    sfx SfxCash
    deliver

-- | An empty stockpile.
noSpares :: Seq Int
noSpares = Seq.fromList [0 | _ <- every :: [Weapon]]

-- | How many of a weapon are in the stockpile.
spare :: Game -> Weapon -> Int
spare g w = Seq.index (gGuns g) (fromEnum w)

-- | Adds to the stockpile, or takes away.
stock :: MonadState Game m => Int -> Weapon -> m ()
stock n w = modify' $ \g -> g {gGuns = adjustS (+ n) (fromEnum w) (gGuns g)}

-- | Swaps a merc's weapon with one from the stockpile.
equip :: MonadState Game m => MercId -> Weapon -> m ()
equip m w = do
  g <- get
  when (spare g w > 0) $ do
    stock (-1) w
    stock 1 (mWpn (merc g m))
    onMerc m $ \q -> q {mWpn = w}
    sfx SfxReload

-- Missions --------------------------------------------------------------------

startAir :: Campaign ()
startAir = do
  g <- get
  seed <- draw' nextR
  let o = gOp g
      s = oSec o
  modify' $ \h -> h {gAir = beginAir (gShip g) (sectorKind s) (threat g s) (oKind o == AirRaid) seed, gMode = MAir}

-- | Settles a finished flight and moves on to the landing.
finishAir :: Campaign ()
finishAir = do
  g <- get
  let a = gAir g
      o = gOp g
      won = aPhase a == Won
      cash = if won then aCash a else aCash a `quot` 2
      cut = max 1 (oFoes o * 35 `quot` 100)
  put g {gReport = Seq.empty, gCash = gCash g + cash, gShip = (gShip g) {pHull = max (aHull a * 100 `quot` aMaxHull a) 10, pBombs = aBombs a}}
  if oKind o == AirRaid
    then do
      modify' $ \h -> h {gTitle = if won then "RAID BROKEN" else "RAID GOT THROUGH"}
      report ("Salvage collected: $" ++ show cash ++ ".")
      if won then report (sectorName (oSec o) ++ " never even heard the sirens.") else raidDamage
      setMode MReport
    else do
      if won
        then do
          modify' $ \h -> h {gOp = o {oFoes = max (oFoes o - cut) 2}}
          say ("Air assault: " ++ show cut ++ " defenders knocked out, $" ++ show cash ++ " salvage.")
        else do
          modify' $ \h -> h {gOp = o {oFoes = oFoes o + 1}}
          forM_ (squad g (oFrom o)) $ \i -> do
            hurts <- draw' (rangeR 12 28)
            onMerc i $ \m -> m {mHp = max (mHp m - hurts) 8}
          say "The gunship went down hard. The squad is hurt and the garrison is awake."
      startGround

-- | What an unopposed raid costs.
raidDamage :: Campaign ()
raidDamage = do
  g <- get
  let s = oSec (gOp g)
      lost = min (sectorIncome s * 2) (max (gCash g) 0)
      note = "Bombers wrecked " ++ sectorName s ++ ": $" ++ show lost ++ " lost."
  put g {gCash = gCash g - lost}
  onSector s $ \q -> q {sMilitia = max (sMilitia q - 2) 0}
  report note
  say note

startGround :: Campaign ()
startGround = do
  g <- get
  let o = gOp g
      s = oSec o
      f = oFrom o
      def = oKind o == Defence
      team = [enlist i (merc g i) | i <- squad g (if def then s else f)]
      edge
        | fx < sx = FromWest
        | fx > sx = FromEast
        | fy < sy = FromNorth
        | otherwise = FromSouth
      (fx, fy) = sectorXY f
      (sx, sy) = sectorXY s
  if null team
    then setMode MMap
    else do
      seed <- draw' nextR
      modify' $ \h -> h {gTac = newTac, gBattles = gBattles h + 1, gMode = MGround}
      onTac $ do
        -- the same sector always has the same terrain
        buildTac (sectorKind s) (terrainSeed s)
        modify' $ \t -> t {tRng = newRng seed}
        deploy
          Deployment
            { dSquad = team
            , dFoes = oFoes o
            , dMilitia = if def then sMilitia (sector g s) else 0
            , dHard = threat g s `quot` 2 + distHome s `quot` 2
            , dEdge = edge
            , dDefend = def
            , dNight = isNight (gHour g)
            }

-- | Decides what the battlefield of a sector looks like.
terrainSeed :: SectorId -> Word32
terrainSeed (SectorId s) = fromIntegral (s * 7919 + 13)

-- | Where a beaten squad goes.
fallback :: SectorId -> Campaign SectorId
fallback s = gets $ \g -> case filter (sOurs . sector g) (neighbours s) of
  n : _ -> n
  [] -> home

-- | Writes the battle back into the campaign.
finishGround :: Campaign ()
finishGround = do
  g <- get
  let t = gTac g
      o = gOp g
      s = oSec o
      won = tDone t == Victory
      def = oKind o == Defence
      units = unitList t
      count p = length (filter p units)
      kept u = uAlive u || (won && uHp u > bleedOut)
      dead = count (\u -> uTeam u == Mercs && not (kept u))
      militia = count (\u -> uTeam u == Militia && uAlive u)
      found = if def then 0 else 500 + distHome s * 90
      loot = toList (tLoot t)
  put g {gReport = Seq.empty}
  forM_ [(i, u) | u <- units, uTeam u == Mercs, Just i <- [uMerc u]] $ \(i, u) -> do
    let name = nick i
        saved = kept u && not (uAlive u)
    onMerc i $ \m ->
      let hp = if saved then 6 else max (uHp u) 0
       in m {mHp = if kept u then hp else 0, mGren = uGren u, mKits = uKits u, mKills = mKills m + uKills u, mState = if kept u then mState m else Killed}
    if saved
      then report (name ++ ": carried out badly wounded")
      else
        if uAlive u
          then do
            report (name ++ ": " ++ show (uKills u) ++ " kills, " ++ show (uHp u) ++ "/" ++ show (uMaxHp u) ++ " HP, +" ++ show (uXp u) ++ " XP")
            giveXp i (uXp u + if won then 15 else 0)
          else report (name ++ ": killed in action")
  modify' $ \h -> h {gKills = gKills h + count (\u -> uTeam u == Regime && not (uAlive u))}
  when def $ onSector s $ \q -> q {sMilitia = militia + max (sMilitia q - 6) 0}
  title $
    if won
      then if def then "SECTOR HELD" else "SECTOR CAPTURED"
      else if dead > 0 && mercsLeft t == 0 then "SQUAD WIPED OUT" else "RETREAT"
  if won
    then do
      when (found > 0) $ do
        modify' $ \h -> h {gCash = gCash h + found}
        report ("Seized funds: $" ++ show found)
      mapM_ (stock 1) loot
      unless (null loot) $ report ("Weapons recovered: " ++ show (length loot))
      unless def $ do
        gets (`squad` oFrom o) >>= moveTo s
        capture s
        modify' $ \h -> h {gSel = s, gPick = Nothing}
        say (sectorName s ++ " is ours.")
    else
      if def
        then do
          to <- fallback s
          gets (`squad` s) >>= moveTo to
          onSector s $ \q -> q {sOurs = False, sMilitia = 0, sFoes = max (foesLeft t) 2}
          modify' $ \h -> h {gSel = to}
          say (sectorName s ++ " was lost.")
        else do
          onSector s $ \q -> q {sFoes = max (foesLeft t) 1, sSeen = True}
          say ("The attack on " ++ sectorName s ++ " failed.")
  setMode (if won && s == capital && not def then MWon else MReport)
  where
    title x = modify' $ \h -> h {gTitle = x}

-- | Leaves the report. Battles take time on the clock.
afterReport :: Campaign ()
afterReport = do
  k <- gets (oKind . gOp)
  modify' $ \g -> g {gMode = MMap, gWantSave = True}
  pass (if k == Assault then 4 else 1)
  checkLost

-- | Gives up a defended sector without a fight.
abandon :: Campaign ()
abandon = do
  g <- get
  let o = gOp g
      s = oSec o
  to <- fallback s
  moveTo to (squad g s)
  left <- autoDefend (oFoes o) (sMilitia (sector g s))
  onSector s $ \q -> q {sMilitia = left}
  if left > 0
    then say ("The militia held " ++ sectorName s ++ " alone!")
    else do
      onSector s $ \q -> q {sOurs = False, sFoes = max (oFoes o) 2}
      say (sectorName s ++ " was abandoned to the regime.")
  modify' $ \h -> h {gSel = to, gPick = Nothing, gMode = MMap}

-- | Breaks off a battle; soldiers under fire take parting shots.
retreat :: Campaign ()
retreat = do
  g <- get
  let t = gTac g
  when (tDone t == Fighting && tMover t == Nothing && tWait t <= 0) $ do
    let foes = [e | e <- unitList t, uAlive e, uTeam e == Regime]
        hot u = any (\e -> dist (uX e) (uY e) (uX u) (uY u) < 9 && sees t e u) foes
    units <- forM (tUnits t) $ \u ->
      if uTeam u == Mercs && uAlive u && hot u
        then (\n -> u {uHp = max (uHp u - n) 5}) <$> draw' (rangeR 4 16)
        else pure u
    modify' $ \h -> h {gTac = t {tUnits = units, tDone = Retreated}}
