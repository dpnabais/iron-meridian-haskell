-- | Setting up a battle: turning soldiers into units and placing both sides.
module Iron.Rules.Tac.Deploy (Deployment (..), deploy, enlist) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Maybe
import Data.Sequence ((|>))
import Iron.Base.Maths
import Iron.Rules.Data
import Iron.Rules.Grid
import Iron.Rules.Tac.State
import Iron.Rules.Tac.Sight
import Iron.Rules.Types

-- | Everything that decides how a battle starts.
data Deployment = Deployment
  { dSquad :: [Unit]
  , dFoes, dMilitia :: Int
  , dHard :: Int -- ^ how well trained and armed the regime is
  , dEdge :: Edge -- ^ where the attackers come from
  , dDefend, dNight :: Bool
  }

-- | Whether a side starts dug in around the middle or arrives at the edge.
data Start = Middle | AtEdge deriving (Eq)

-- | Places both sides on the terrain already built.
deploy :: Deployment -> Battle ()
deploy (Deployment squad foes militia hard edge defend night) = do
  modify' $ \t ->
    newTac {tRng = tRng t, tSnd = tSnd t, tGround = tGround t, tObj = tObj t, tObjHp = tObjHp t, tNight = night, tDefend = defend}
  -- the connected ground everyone must stand on
  let starts = [(13, 13), (2, 2), (23, 2), (2, 23), (23, 23), (2, 13), (23, 13), (13, 2), (13, 23)]
      reached c = gets (isJust . (`costTo` c) . tReach)
  sizes <- forM starts $ \(x, y) -> do
    ok <- gets (\t -> free t x y)
    if ok
      then explore (cell x y) ThroughPeople False >> (\r -> (length (filter id r), (x, y))) <$> mapM (reached . uncurry cell) tiles
      else pure (0, (x, y))
  let (_, (bx, by)) = foldl' (\b s -> if fst s > fst b then s else b) (0, (13, 13)) sizes
  explore (cell bx by) ThroughPeople False
  ground <- gets tReach
  let join u = modify' $ \t -> t {tUnits = tUnits t |> u}
      connected c = isJust (costTo ground c)
      (ours, theirs) = if defend then (Middle, AtEdge) else (AtEdge, Middle)
      outward = edgeFacing edge
  forM_ squad $ \s -> do
    u <- place connected ours edge s
    join u {uDir = if defend then outward else opposite outward}
  forM_ [0 .. min militia 6 - 1] $ \i -> do
    mrk <- (52 +) <$> below' 15
    soldier Militia mrk 1 (if i `rem` 3 == 0 then AK7 else Kestrel) 0 >>= place connected ours edge >>= join
  forM_ [0 .. foes - 1] $ \i -> do
    elite <- chance' (max (hard * 5 - 12) 0)
    let plus n = if elite then n else 0
    w <- below' (iclamp (1 + hard `quot` 2) 1 6 + 1)
    mrk <- below' 14
    s <- soldier Regime (42 + hard * 2 + mrk + plus 14) (1 + hard `quot` 3 + plus 2) (toEnum (min (w + plus 2) (fromEnum (maxBound :: Weapon)))) (if elite then 2 else if hard > 5 then 1 else 0)
    gren <- chance' (10 + hard * 4)
    u <- place connected theirs edge s
    d <- toEnum <$> below' 8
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
    { uTeam = Mercs, uMerc = Nothing, uX = 0, uY = 0, uHp = 1, uMaxHp = 1, uAp = 20, uAgi = 0, uMrk = 0, uMed = 0, uLvl = 1, uWpn = Marlin
    , uAmmo = 0, uGren = 0, uKits = 0, uArmor = 0, uCrouch = False, uDir = East, uAlive = True, uAlert = False, uSeen = False
    , uElite = False, uXp = 0, uKills = 0, uMv = 0, uFx = 0, uFy = 0, uHurt = 0
    }

soldier :: Team -> Int -> Int -> Weapon -> Int -> Battle Unit
soldier team mrk lvl wpn armor = do
  hp <- (\n -> 46 + n + lvl * 4) <$> below' 18
  agi <- (\n -> 50 + n + lvl * 2) <$> below' 25
  pure blank {uTeam = team, uHp = hp, uMaxHp = hp, uAgi = agi, uMrk = mrk, uLvl = lvl, uWpn = wpn, uAmmo = wMag (weapon wpn), uArmor = armor}

-- | A merc as a tactical unit.
enlist :: MercId -> Merc -> Unit
enlist i m =
  blank
    { uMerc = Just i, uHp = mHp m, uMaxHp = mMaxHp m, uAgi = mAgi m, uMrk = mMrk m, uMed = mMed m, uLvl = mLvl m, uWpn = mWpn m
    , uAmmo = wMag (weapon (mWpn m)), uGren = mGren m, uKits = mKits m, uArmor = mArmor m, uAlert = True, uSeen = True
    }

-- | Finds a standing spot: near the middle, or on an edge strip.
place :: (Cell -> Bool) -> Start -> Edge -> Unit -> Battle Unit
place connected from edge u = go 0
  where
    go n
      | n >= (600 :: Int) = do
          t <- get
          pure $ case [(x, y) | (x, y) <- tiles, connected (cell x y), free t x y] of
            (x, y) : _ -> u {uX = x, uY = y}
            [] -> u
      | otherwise = do
          x <- below' mapN
          y <- below' mapN
          t <- get
          let deep = n `quot` 40
              -- how far in from the attackers' edge, and how far along it
              (inward, along) = case edge of
                FromWest -> (x, y)
                FromEast -> (mapN - 1 - x, y)
                FromNorth -> (y, x)
                FromSouth -> (mapN - 1 - y, x)
              fits
                -- keep defenders away from the attackers' edge
                | from == Middle = inward > 11 - deep `quot` 3 && x > 1 && y > 1 && x < mapN - 2 && y < mapN - 2
                | otherwise = inward < 3 + deep && abs (along - 13) < 5 + deep
          if fits && connected (cell x y) && free t x y then pure u {uX = x, uY = y} else go (n + 1)
