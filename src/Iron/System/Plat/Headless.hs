-- | A windowless system for automated playtests, chosen with IRON_HEADLESS=1.
--
-- IRON_BOT=1..3 plays easy, normal or hard by itself (11..13 skips drawing battles), IRON_FRAMES caps
-- the run, IRON_SHOTS="12,300" dumps those frames, IRON_SHOT_EVERY=N dumps regularly, IRON_OUT is the
-- folder, IRON_PCM records the sound, IRON_SAVE names a save file, and IRON_SCRIPT is a text file of
-- "frame op args" lines: m x y moves the pointer, c and r click there, k presses a key code.
module Iron.System.Plat.Headless (openHeadless) where

import Control.Monad
import Data.Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import Data.IORef
import Data.Maybe
import Data.Word
import Foreign.Ptr
import Foreign.Storable
import Iron.Base.Maths
import Iron.Draw.Pixels (screenH, screenW)
import Iron.Rules.Input
import Iron.System.Plat
import System.Environment
import System.FilePath
import System.IO
import Text.Printf (printf)

openHeadless :: IO Plat
openHeadless = do
  limit <- envInt "IRON_FRAMES" 600
  every <- envInt "IRON_SHOT_EVERY" 0
  out <- fromMaybe "." <$> lookupEnv "IRON_OUT"
  shots <- maybe [] (\s -> read ("[" ++ s ++ "]")) <$> lookupEnv "IRON_SHOTS" :: IO [Int]
  script <- maybe (pure []) (fmap (map words . lines) . readFile) =<< lookupEnv "IRON_SCRIPT"
  save <- lookupEnv "IRON_SAVE"
  pcm <- traverse (`openBinaryFile` WriteMode) =<< lookupEnv "IRON_PCM"
  keys <- newKeys
  clock <- newIORef (0 :: Int)
  samples <- newIORef (0 :: Int)
  let poll = do
        modifyIORef' clock (+ 1)
        t <- readIORef clock
        releaseAll keys
        forM_ script $ \case
          f : op : args | read f == t -> event op (map read args)
          _ -> pure ()
        s <- snapshot keys
        if t > limit
          then do
            n <- readIORef samples
            forM_ pcm hClose
            hPutStrLn stderr ("end frame=" ++ show t ++ " samples=" ++ show n)
            pure Nothing
          else pure (Just s)
      event op args = case (op, args) of
        ("m", [x, y]) -> point x y
        ("c", [x, y]) -> point x y >> keyEvent keys (Just kMouse) True
        ("r", [x, y]) -> point x y >> keyEvent keys (Just kMouseRight) True
        ("k", [k]) -> keyEvent keys (keyFromCode k) True
        _ -> pure ()
      point x y = setMouse keys x y screenW screenH
      present p = do
        t <- readIORef clock
        when ((every > 0 && t `rem` every == 0) || t `elem` shots) $ writeFrame (out </> printf "f%06d.ppm" t) p
      push p n = do
        modifyIORef' samples (+ n)
        forM_ pcm $ \h -> hPutBuf h p (n * 2)
  pure
    Plat
      { platPoll = poll
      , platPresent = present
      , platAudioNeed = pure 368
      , platAudioPush = push
      , platSeed = fromIntegral <$> envInt "IRON_SEED" 7
      , platToggleFull = pure ()
      , platSave = \ws -> maybe (pure True) (`fileSave` ws) save
      , platLoad = maybe (pure []) fileLoad save
      , platBot = envInt "IRON_BOT" 0
      , platNote = noteTo ((\t -> "f=" ++ show t ++ " ") <$> readIORef clock)
      }

-- | Writes a frame as a PPM picture.
writeFrame :: FilePath -> Ptr Word32 -> IO ()
writeFrame path px = do
  body <- BI.create (screenW * screenH * 3) $ \o -> range 0 (screenW * screenH) $ \i -> do
    p <- peekElemOff px i
    pokeByteOff o (i * 3) (fromIntegral (p `shiftR` 16) :: Word8)
    pokeByteOff o (i * 3 + 1) (fromIntegral (p `shiftR` 8) :: Word8)
    pokeByteOff o (i * 3 + 2) (fromIntegral p :: Word8)
  B.writeFile path (BC.pack ("P6\n" ++ show screenW ++ " " ++ show screenH ++ "\n255\n") <> body)
