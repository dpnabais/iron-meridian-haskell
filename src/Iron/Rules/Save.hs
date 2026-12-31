-- | Turning a campaign into numbers and back, with a version and a checksum.
-- The layout matches the original game, so a save file copied from it can be continued here.
module Iron.Rules.Save (pack, unpack, saveLength) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Bits
import Data.Foldable
import Data.Int
import qualified Data.Sequence as Seq
import Data.Word
import Iron.Base.Rng
import Iron.Rules.Data
import Iron.Rules.Game
import Iron.Rules.Types

version :: Int
version = 3

saveLength :: Int
saveLength = 7 + 12 * 14 + 48 * 4 + 8 + 8 + 1

checksum :: [Int] -> Int
checksum = signed . foldl' (\h v -> (h `xor` fromIntegral v) * 0x01000193) 0x811c9dc5

-- | Words are stored as signed 32-bit numbers.
signed :: Word32 -> Int
signed w = fromIntegral (fromIntegral w :: Int32)

pack :: Game -> [Int]
pack g = body ++ [checksum body]
  where
    body =
      [version, fromEnum (gLevel g), gCash g, gHour g, gKills g, gBattles g, signed (rngWord (gRng g))]
        ++ concatMap fromMerc (gMercs g)
        ++ concatMap (\s -> [fromEnum (sOurs s), sFoes s, sMilitia s, fromEnum (sSeen s)]) (gSect g)
        ++ fromShip (gShip g)
        ++ toList (gGuns g)
    fromMerc m =
      [ fromEnum (mState m), let SectorId s = mSec m in s, mHp m, mMaxHp m, mAgi m, mMrk m, mMed m, mLvl m, mXp m
      , fromEnum (mWpn m), mArmor m, mGren m, mKits m, mKills m
      ]
    fromShip p = [fromEnum (pGun p), pGunLv p, fromEnum (pPod p), pShield p, pGen p, pArmor p, pHull p, pBombs p]

-- | Restores a packed campaign, or Nothing if the numbers are damaged or from another version.
unpack :: [Int] -> Game -> Maybe Game
unpack ws g
  | length body /= saveLength - 1 || take 1 body /= [version] || take 1 rest /= [checksum body] = Nothing
  | otherwise = finish =<< evalStateT parse body
  where
    (body, rest) = splitAt (saveLength - 1) ws
    number = StateT $ \case
      v : vs -> Just (v, vs)
      [] -> Nothing
    -- numbers that stand for a choice are checked, so a damaged file cannot make an impossible one
    choice :: forall a. (Bounded a, Enum a) => StateT [Int] Maybe a
    choice = number >>= \v -> if v >= 0 && v <= fromEnum (maxBound :: a) then pure (toEnum v) else lift Nothing
    sectorId = number >>= \v -> if SectorId v `elem` sectors then pure (SectorId v) else lift Nothing
    flag = (== 1) <$> number
    parse = do
      _ <- number
      level <- choice
      cash <- number
      hour <- number
      kills <- number
      battles <- number
      seed <- number
      mercs <- replicateM 12 $
        Merc <$> choice <*> sectorId <*> number <*> number <*> number <*> number <*> number <*> number <*> number <*> choice <*> number <*> number <*> number <*> number
      sect <- replicateM 48 (Sector <$> flag <*> number <*> number <*> flag)
      ship <- Ship <$> choice <*> number <*> choice <*> number <*> number <*> number <*> number <*> number
      guns <- replicateM 8 number
      pure
        g
          { gLevel = level, gCash = cash, gHour = hour, gKills = kills, gBattles = battles, gRng = Rng (fromIntegral seed)
          , gMercs = Seq.fromList mercs, gSect = Seq.fromList sect, gShip = ship, gGuns = Seq.fromList guns
          , gLog = Seq.empty, gPick = Nothing, gMode = MMap
          , gSel = last (home : [mSec m | m <- mercs, mState m == Hired])
          }
    finish h = Just (execState (say ("Campaign restored. Day " ++ show (day (gHour h)) ++ ".")) h)
