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
      [version, gLevel g, gCash g, gHour g, gKills g, gBattles g, signed (rngWord (gRng g))]
        ++ concatMap fromMerc (gMercs g)
        ++ concatMap (\s -> [fromEnum (sOurs s), sFoes s, sMilitia s, fromEnum (sSeen s)]) (gSect g)
        ++ map ($ gShip g) [pGun, pGunLv, pPod, pShield, pGen, pArmor, pHull, pBombs]
        ++ toList (gGuns g)
    fromMerc m =
      fromEnum (mState m) : map ($ m) [mSec, mHp, mMaxHp, mAgi, mMrk, mMed, mLvl, mXp, mWpn, mArmor, mGren, mKits, mKills]

-- | Restores a packed campaign, or Nothing if the numbers are damaged or from another version.
unpack :: [Int] -> Game -> Maybe Game
unpack ws g
  | length body /= saveLength - 1 || take 1 body /= [version] || take 1 rest /= [checksum body] = Nothing
  | otherwise = finish =<< evalStateT parse body
  where
    (body, rest) = splitAt (saveLength - 1) ws
    next = StateT $ \case
      v : vs -> Just (v, vs)
      [] -> Nothing
    within lo hi = next >>= \v -> if v >= lo && v <= hi then pure v else lift Nothing
    flag = (== 1) <$> next
    parse = do
      _ <- next
      level <- within 0 2
      cash <- next
      hour <- next
      kills <- next
      battles <- next
      seed <- next
      mercs <- replicateM 12 $ do
        st <- within 0 2
        Merc (toEnum st) <$> within 0 47 <*> next <*> next <*> next <*> next <*> next <*> next <*> next <*> within 0 7 <*> next <*> next <*> next <*> next
      sect <- replicateM 48 (Sector <$> flag <*> next <*> next <*> flag)
      ship <- Ship <$> within 0 4 <*> next <*> within 0 3 <*> next <*> next <*> next <*> next <*> next
      guns <- replicateM 8 next
      pure
        g
          { gLevel = level, gCash = cash, gHour = hour, gKills = kills, gBattles = battles, gRng = Rng (fromIntegral seed)
          , gMercs = Seq.fromList mercs, gSect = Seq.fromList sect, gShip = ship, gGuns = Seq.fromList guns
          , gLog = Seq.empty, gPick = -1, gMode = MMap
          , gSel = last (home : [mSec m | m <- mercs, mState m == Hired])
          }
    finish h = Just (execState (say ("Campaign restored. Day " ++ show (day (gHour h)) ++ ".")) h)
