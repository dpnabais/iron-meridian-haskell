-- | Records shared by the campaign, the shooter and the ground battle, plus sequence helpers.
module Iron.Rules.Types where

import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq

data MercState = ForHire | Hired | Killed deriving (Eq, Enum, Show)

data Merc = Merc
  { mState :: MercState
  , mSec, mHp, mMaxHp, mAgi, mMrk, mMed, mLvl, mXp, mWpn, mArmor, mGren, mKits, mKills :: Int
  }
  deriving (Eq, Show)

data Sector = Sector
  { sOurs :: Bool
  , sFoes, sMilitia :: Int
  , sSeen :: Bool
  }
  deriving (Eq, Show)

data Ship = Ship
  { pGun, pGunLv, pPod, pShield, pGen, pArmor :: Int
  , pHull :: Int -- ^ in percent
  , pBombs :: Int
  }
  deriving (Eq, Show)

newShip :: Ship
newShip = Ship {pGun = 0, pGunLv = 1, pPod = 0, pShield = 1, pGen = 1, pArmor = 1, pHull = 100, pBombs = 2}

data OpKind = Assault | Defence | AirRaid deriving (Eq, Enum, Show)

-- | What the next battle is about.
data Op = Op
  { oSec, oFrom :: Int
  , oKind :: OpKind
  , oFoes :: Int
  , oByAir :: Bool
  }
  deriving (Eq, Show)

-- Sequences whose elements are always evaluated -------------------------------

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
