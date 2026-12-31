-- | The vocabulary of the game: what things are called, and what a soldier, sector and gunship are.
--
-- Anything that is one of a fixed set of choices is a type here rather than a number, so a wall
-- cannot be passed where a weapon is expected, and a @case@ that forgets one is a compiler warning.
module Iron.Rules.Types where

import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq

-- Names for one particular thing ------------------------------------------------

-- | A soldier who can be hired, by position in the list of twelve.
newtype MercId = MercId Int deriving (Eq, Ord, Show)

-- | A square of the strategy map, counted row by row from the north-west.
newtype SectorId = SectorId Int deriving (Eq, Ord, Show)

-- | Somebody in the current ground battle.
newtype UnitId = UnitId Int deriving (Eq, Ord, Show)

-- The campaign ------------------------------------------------------------------

data Difficulty = Easy | Normal | Hard deriving (Eq, Ord, Enum, Bounded, Show)

data SectorKind
  = Sea | Beachhead | Farmland | Jungle | Desert | Town | Mine | Airfield | MissileSite | Capital
  deriving (Eq, Enum, Bounded, Show)

data Sector = Sector
  { sOurs :: Bool
  , sFoes, sMilitia :: Int
  , sSeen :: Bool
  }
  deriving (Eq, Show)

data MercState = ForHire | Hired | Killed deriving (Eq, Enum, Bounded, Show)

data Merc = Merc
  { mState :: MercState
  , mSec :: SectorId
  , mHp, mMaxHp, mAgi, mMrk, mMed, mLvl, mXp :: Int
  , mWpn :: Weapon
  , mArmor, mGren, mKits, mKills :: Int
  }
  deriving (Eq, Show)

data OpKind = Assault | Defence | AirRaid deriving (Eq, Enum, Show)

-- | What the next battle is about.
data Op = Op
  { oSec, oFrom :: SectorId
  , oKind :: OpKind
  , oFoes :: Int
  , oByAir :: Bool
  }
  deriving (Eq, Show)

-- | Sound effects. The rules only name them; "Iron.System.Audio" decides what they sound like.
data Sfx
  = SfxShot | SfxBoom | SfxHit | SfxClick | SfxCash | SfxAlarm | SfxLaser | SfxPower
  | SfxRifle | SfxStep | SfxHurt | SfxBigBoom | SfxReload | SfxRocket
  deriving (Eq, Show, Enum, Bounded)

-- The gunship ------------------------------------------------------------------

data Gun = PulseCannon | ScatterVulcan | LanceBeam | RocketRack | WaveEmitter
  deriving (Eq, Enum, Bounded, Show)

data Pod = NoPods | TwinMiniguns | HomingDarts | PlasmaOrbs deriving (Eq, Enum, Bounded, Show)

data Ship = Ship
  { pGun :: Gun
  , pGunLv :: Int
  , pPod :: Pod
  , pShield, pGen, pArmor :: Int
  , pHull :: Int -- ^ in percent
  , pBombs :: Int
  }
  deriving (Eq, Show)

newShip :: Ship
newShip = Ship {pGun = PulseCannon, pGunLv = 1, pPod = NoPods, pShield = 1, pGen = 1, pArmor = 1, pHull = 100, pBombs = 2}

-- | The parts of the gunship that can be raised to level five.
data System = GunPower | Shielding | Generator | Plating deriving (Eq, Enum, Bounded, Show)

systemLevel :: System -> Ship -> Int
systemLevel k = case k of
  GunPower -> pGunLv
  Shielding -> pShield
  Generator -> pGen
  Plating -> pArmor

upgrade :: System -> Ship -> Ship
upgrade k p = case k of
  GunPower -> p {pGunLv = pGunLv p + 1}
  Shielding -> p {pShield = pShield p + 1}
  Generator -> p {pGen = pGen p + 1}
  Plating -> p {pArmor = pArmor p + 1}

-- The ground battle -------------------------------------------------------------

-- | From the worst to the best, which is the order the regime hands them out in.
data Weapon = Marlin | Ruger | Kestrel | Breacher | AK7 | Volker | Hammer | Longbow
  deriving (Eq, Ord, Enum, Bounded, Show)

data Terrain = Grass | Sand | Dirt | Floor | Water | Road | Metal deriving (Eq, Enum, Bounded, Show)

-- | What stands on a tile.
data Object = Empty | Wall | Window | Door | Tree | Crate | Sandbags | Rock | Bush | Rubble | Barrel
  deriving (Eq, Enum, Bounded, Show)

data Zone = Body | Head | Legs deriving (Eq, Enum, Bounded, Show)

-- | How a shot is taken. Each step of extra aim costs action points and adds accuracy.
data Aim = Aim {aimExtra :: Int, aimZone :: Zone, aimBurst :: Bool} deriving (Eq, Show)

-- | The quickest shot: no extra aim, at the body, one round.
snapShot :: Aim
snapShot = Aim {aimExtra = 0, aimZone = Body, aimBurst = False}

-- | The edge of the battlefield the attackers come from.
data Edge = FromWest | FromEast | FromNorth | FromSouth deriving (Eq, Enum, Bounded, Show)

-- | The eight ways a soldier can face, clockwise. South is toward larger y.
data Facing = East | SouthEast | South | SouthWest | West | NorthWest | North | NorthEast
  deriving (Eq, Enum, Bounded, Show)

-- | One tile in that direction.
step :: Facing -> (Int, Int)
step d = case d of
  East -> (1, 0)
  SouthEast -> (1, 1)
  South -> (0, 1)
  SouthWest -> (-1, 1)
  West -> (-1, 0)
  NorthWest -> (-1, -1)
  North -> (0, -1)
  NorthEast -> (1, -1)

opposite :: Facing -> Facing
opposite d = toEnum ((fromEnum d + 4) `rem` 8)

edgeFacing :: Edge -> Facing
edgeFacing e = case e of
  FromWest -> West
  FromEast -> East
  FromNorth -> North
  FromSouth -> South

-- Choices -----------------------------------------------------------------------

-- | Every value of a type, in order.
every :: (Bounded a, Enum a) => [a]
every = [minBound .. maxBound]

-- | The choice after this one, going round.
next :: (Bounded a, Enum a, Eq a) => a -> a
next x = if x == maxBound then minBound else succ x

-- Sequences whose elements are always evaluated ---------------------------------

mapS :: (a -> b) -> Seq a -> Seq b
mapS f = foldl' (\acc x -> let !y = f x in acc |> y) Seq.empty

-- | Removes an element by moving the last one into its place.
swapRemove :: Int -> Seq a -> Seq a
swapRemove n s
  | n >= l = Seq.take l s
  | otherwise = Seq.update n (Seq.index s l) (Seq.take l s)
  where
    l = Seq.length s - 1

adjustS :: (a -> a) -> Int -> Seq a -> Seq a
adjustS = Seq.adjust'
