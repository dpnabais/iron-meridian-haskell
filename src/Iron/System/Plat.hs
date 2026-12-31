-- | What the game asks of an operating system, and the parts every system shares.
module Iron.System.Plat
  ( Plat (..)
  , Keys, newKeys, keyEvent, releaseAll, setMouse, mouseOut, setWheel, snapshot
  , fit, newPacer, frameLimit, fileSave, fileLoad, envInt, noteTo
  ) where

import Control.Exception
import Control.Monad
import Data.Array.IO
import Data.Array.Unboxed
import Data.Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.Int
import Data.Maybe
import Data.Word
import Foreign.Ptr
import GHC.Clock (getMonotonicTimeNSec)
import Iron.Draw.Pixels (screenH, screenW)
import System.Directory
import System.Environment
import System.FilePath
import System.IO
import Text.Read (readMaybe)

-- | One window, one input snapshot, one stream of sound and one save file.
data Plat = Plat
  { platPoll :: IO (Maybe (UArray Int Int)) -- ^ waits for the next 60 Hz frame; Nothing means quit
  , platPresent :: Ptr Word32 -> IO ()
  , platAudioNeed :: IO Int -- ^ how many mono 22050 Hz samples are wanted now
  , platAudioPush :: Ptr Int16 -> Int -> IO ()
  , platSeed :: IO Word32
  , platToggleFull :: IO ()
  , platSave :: [Int] -> IO Bool
  , platLoad :: IO [Int]
  , platBot :: IO Int -- ^ non-zero when an automated playtest should drive the game
  , platNote :: Int -> Int -> Int -> IO ()
  }

-- Input -----------------------------------------------------------------------

-- | Slots 0..59 hold key bits (0 held, 1 just pressed); 60..62 are the pointer and the wheel.
newtype Keys = Keys (IOUArray Int Int)

newKeys :: IO Keys
newKeys = Keys <$> newArray (0, 63) 0

keyEvent :: Keys -> Maybe Int -> Bool -> IO ()
keyEvent (Keys a) code isDown = forM_ code $ \k -> do
  v <- readArray a k
  writeArray a k $ if not isDown then v .&. 2 else if testBit v 0 then v else 3

releaseAll :: Keys -> IO ()
releaseAll (Keys a) = forM_ [0 .. 59] $ \k -> readArray a k >>= writeArray a k . (.&. 2)

setWheel :: Keys -> Int -> IO ()
setWheel (Keys a) = writeArray a 62

-- | The state for this frame; presses and the wheel are then forgotten.
snapshot :: Keys -> IO (UArray Int Int)
snapshot (Keys a) = do
  s <- freeze a
  forM_ [0 .. 59] $ \k -> writeArray a k ((s :: UArray Int Int) ! k .&. 1)
  writeArray a 62 0
  pure s

-- | Where the 640x360 frame sits inside a window: x, y, width, height.
fit :: Int -> Int -> (Int, Int, Int, Int)
fit w h = ((w - a') `quot` 2, (h - b') `quot` 2, a', b')
  where
    tall = w * screenH `quot` screenW
    (a, b) = if tall > h then (h * screenW `quot` screenH, h) else (w, tall)
    a' = max a 1
    b' = max b 1

-- | Takes a pointer position in a window of the given size.
setMouse :: Keys -> Int -> Int -> Int -> Int -> IO ()
setMouse (Keys a) px py w h = do
  let (x, y, fw, fh) = fit w h
  writeArray a 60 (min (max ((px - x) * screenW `quot` fw) 0) (screenW - 1))
  writeArray a 61 (min (max ((py - y) * screenH `quot` fh) 0) (screenH - 1))

-- | Outside the window the pointer must not scroll the battlefield.
mouseOut :: Keys -> IO ()
mouseOut (Keys a) = do
  readArray a 60 >>= writeArray a 60 . min (screenW - 5) . max 4
  readArray a 61 >>= writeArray a 61 . min (screenH - 5) . max 4

-- Time ------------------------------------------------------------------------

-- | An action that waits for the next sixtieth of a second, given a way to sleep for microseconds.
newPacer :: (Int -> IO ()) -> IO (IO ())
newPacer sleep = do
  next <- newIORef =<< getMonotonicTimeNSec
  pure $ do
    due <- (+ 16666667) <$> readIORef next
    now <- getMonotonicTimeNSec
    if due + 100000000 < now
      then writeIORef next now -- far behind: do not try to catch up
      else do
        writeIORef next due
        when (due > now) $ sleep (fromIntegral ((due - now) `quot` 1000))

-- | Says when a run capped by IRON_FRAMES is over.
frameLimit :: IO (IO Bool)
frameLimit = do
  limit <- envInt "IRON_FRAMES" 0
  count <- newIORef (0 :: Int)
  pure $ do
    modifyIORef' count (+ 1)
    n <- readIORef count
    pure (limit > 0 && n > limit)

-- Files and settings ----------------------------------------------------------

magic :: Int32
magic = 0x4D455249

-- | Writes the words to a new file first, so a failure never damages an existing save.
fileSave :: FilePath -> [Int] -> IO Bool
fileSave path ws = fmap (either (\e -> const False (e :: IOException)) (const True)) . try $ do
  createDirectoryIfMissing True (takeDirectory path)
  let tmp = path <.> "tmp"
      int = BB.int32LE . fromIntegral
  BL.writeFile tmp (BB.toLazyByteString (BB.int32LE magic <> int (length ws) <> foldMap int ws))
  renameFile tmp path

-- | The saved words, or nothing when there is no readable save.
fileLoad :: FilePath -> IO [Int]
fileLoad path = do
  r <- try (B.readFile path)
  pure $ case r of
    Left e -> const [] (e :: IOException)
    Right b -> case int32s b of
      m : n : ws | m == magic && fromIntegral n == length ws -> map fromIntegral ws
      _ -> []

int32s :: B.ByteString -> [Int32]
int32s b
  | B.length b < 4 = []
  | otherwise = fromIntegral word : int32s (B.drop 4 b)
  where
    word = B.foldr' (\byte acc -> acc `shiftL` 8 .|. fromIntegral byte) 0 (B.take 4 b) :: Word32

envInt :: String -> Int -> IO Int
envInt name def = fromMaybe def . (>>= readMaybe) <$> lookupEnv name

-- | Progress lines for playtests, printed when IRON_LOG is set.
noteTo :: IO String -> Int -> Int -> Int -> IO ()
noteTo prefix t a b = do
  on <- isJust <$> lookupEnv "IRON_LOG"
  when on $ do
    p <- prefix
    hPutStrLn stderr ("note " ++ p ++ "t=" ++ show t ++ " a=" ++ show a ++ " b=" ++ show b)
