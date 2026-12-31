-- | The ground battle as a value, and the small actions every other part is built from.
module Iron.Rules.Tac.State where

import Control.Monad.State.Strict
import Data.Foldable
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Iron.Base.Color
import Iron.Base.Rng
import Iron.Rules.Grid
import Iron.Rules.Types

data Team = Mercs | Regime | Militia deriving (Eq, Enum, Show)

data Unit = Unit
  { uTeam :: Team
  , uMerc :: Maybe MercId -- ^ who this is, when it is one of the hired soldiers
  , uX, uY, uHp, uMaxHp, uAp, uAgi, uMrk, uMed, uLvl :: Int
  , uWpn :: Weapon
  , uAmmo, uGren, uKits, uArmor :: Int
  , uCrouch :: Bool
  , uDir :: Facing
  , uAlive, uAlert, uSeen, uElite :: Bool
  , uXp, uKills :: Int
  , uMv, uFx, uFy :: Int -- ^ sliding between tiles: frames left and where from
  , uHurt :: Int
  }
  deriving (Eq, Show)

data Tracer = Tracer {tcXa, tcYa, tcXb, tcYb :: Float, tcT :: Int, tcHit :: Bool}

-- | A grenade in flight, or a barrel about to go up; the last field is who caused it.
data Lob = Lob {lXa, lYa, lXb, lYb, lT :: Int, lBy :: UnitId}

data Blast = Blast {bX, bY, bT :: Int}

-- | A word floating up from a tile.
data Float' = Float' {fltX, fltY :: Int, fltS :: String, fltCol :: Color, fltT :: Int}

data Outcome = Fighting | Victory | Defeat | Retreated deriving (Eq, Enum, Show)

data Act = Shooting | Grenade | FirstAid deriving (Eq, Enum, Show)

data Tac = Tac
  { tRng :: Rng
  , tSnd :: Seq Sfx
  , tGround :: Grid Terrain
  , tObj :: Grid Object
  , tObjHp :: Grid Int
  , tVis :: Grid Bool
  , tReach :: Reach -- ^ where the selected unit can walk
  , tUnits :: Seq Unit
  , tSel :: Maybe UnitId -- ^ the selected unit
  , tTurn :: Team
  , tRound :: Int
  , tCombat, tNight, tDefend :: Bool
  , tQuiet, tWait :: Int
  , tMover :: Maybe UnitId -- ^ the walking unit
  , tPath :: [Cell] -- ^ tiles still to walk, next one first
  , tCur :: Maybe UnitId -- ^ whose decision it is on a computer side; Nothing when all have moved
  , tTries :: Int
  , tKnown :: Maybe (Int, Int) -- ^ the last place the regime saw a merc
  , tAim :: Aim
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
  , tLoot :: Seq Weapon
  }

type Battle = State Tac

newTac :: Tac
newTac =
  Tac
    { tRng = newRng 1, tSnd = Seq.empty, tGround = filled Grass, tObj = filled Empty, tObjHp = filled 0
    , tVis = filled False, tReach = noReach
    , tUnits = Seq.empty, tSel = Nothing, tTurn = Mercs, tRound = 1, tCombat = False, tNight = False, tDefend = False
    , tQuiet = 0, tWait = 0, tMover = Nothing, tPath = [], tCur = Nothing, tTries = 0, tKnown = Nothing
    , tAim = snapShot {aimExtra = 1}, tAct = Shooting, tCamX = 0, tCamY = 0, tToX = 0, tToY = 0
    , tTracers = Seq.empty, tLobs = Seq.empty, tBlasts = Seq.empty, tFloats = Seq.empty, tMsg = "", tMsgT = 0
    , tBanner = 0, tDone = Fighting, tDoneT = 0, tLoot = Seq.empty
    }

-- Helpers ---------------------------------------------------------------------

unit :: Tac -> UnitId -> Unit
unit t (UnitId n) = Seq.index (tUnits t) n

-- | The tile somebody stands on.
under :: Unit -> Cell
under u = cell (uX u) (uY u)

unitList :: Tac -> [Unit]
unitList = toList . tUnits

-- | Everybody, with their names.
indexed :: Tac -> [(UnitId, Unit)]
indexed t = zip (map UnitId [0 ..]) (unitList t)

unitIds :: Tac -> [UnitId]
unitIds t = map UnitId [0 .. Seq.length (tUnits t) - 1]

getUnit :: UnitId -> Battle Unit
getUnit n = gets (`unit` n)

onUnit :: UnitId -> (Unit -> Unit) -> Battle ()
onUnit (UnitId n) f = modify' $ \t -> t {tUnits = adjustS f n (tUnits t)}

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

-- | Whether something stops people, shelters them, or blocks the view. Bushes and rubble do none of these.
solid, lowCover, opaque :: Object -> Bool
solid o = o `notElem` [Empty, Door, Bush, Rubble]
lowCover o = o `elem` [Crate, Sandbags, Barrel, Window]
opaque o = o `elem` [Wall, Door, Rock]

-- | How much damage an object takes before it falls apart.
tough :: Object -> Int
tough o = case o of
  Empty -> 0
  Wall -> 90
  Window -> 30
  Door -> 30
  Tree -> 60
  Crate -> 40
  Sandbags -> 45
  Rock -> 160
  Bush -> 10
  Rubble -> 0
  Barrel -> 12

-- | Whether somebody could stand on a tile.
free :: Tac -> Int -> Int -> Bool
free t x y = onMap x y && passable t (cell x y) && unitAt t x y == Nothing

-- | Whether a tile is dry and has nothing solid on it.
passable :: Tac -> Cell -> Bool
passable t c = not (solid (gridAt (tObj t) c)) && gridAt (tGround t) c /= Water

-- | The living unit on a tile.
unitAt :: Tac -> Int -> Int -> Maybe UnitId
unitAt t x y = UnitId <$> Seq.findIndexL (\u -> uAlive u && uX u == x && uY u == y) (tUnits t)

hostile :: Team -> Team -> Bool
hostile a b = (a == Regime) /= (b == Regime)
