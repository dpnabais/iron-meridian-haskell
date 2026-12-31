-- | The built-in synthesiser: twenty voices, an echo, sound effects and four songs.
module Iron.System.Audio (Synth, Song (..), newSynth, play, setSong, toggleMusic, render, sampleRate) where

import Control.Monad
import Data.Array.Unboxed
import Data.Bits
import Data.IORef
import Data.Int
import Data.Word
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr
import Foreign.Storable
import Iron.Base.Maths
import Iron.Rules.Types

sampleRate :: Int
sampleRate = 22050

rate :: Float
rate = i2f sampleRate

data Wave = Square | Saw | Triangle | Noise deriving (Eq, Enum)

voices, voiceFields, echoLen :: Int
voices = 20
voiceFields = 8
echoLen = 6600

-- | Voice slots live in a flat buffer so that rendering allocates nothing:
-- phase, step, slide, level, decay, filter, filter state, and the noise register's bits.
data Synth = Synth
  { sV :: !(Ptr Float)
  , sWave :: !(Ptr Word32)
  , sEcho :: !(Ptr Float)
  , sSeq :: !(IORef Seqr)
  }

data Song = TitleTheme | FlightTheme | BattleTheme | CampaignTheme deriving (Eq, Enum, Bounded, Show)

data Seqr = Seqr {qSong :: !(Maybe Song), qNext, qPos, qLeft, qEcho :: !Int, qMusic :: !Bool}

newSynth :: IO Synth
newSynth = do
  v <- zeroed (voices * voiceFields)
  w <- zeroed (voices * 2)
  e <- zeroed echoLen
  Synth v (castPtr w) e <$> newIORef (Seqr Nothing 0 0 0 0 True)
  where
    zeroed n = do
      p <- mallocBytes (n * 4)
      fillBytes p 0 (n * 4)
      pure (p :: Ptr Float)

-- | What a voice should play. The decay is the seconds taken to fall to about a third, and the
-- slide is the pitch factor per second.
data Tone = Tone !Wave !Float !Float !Float !Float !Float

start :: Synth -> Int -> Tone -> IO ()
start s slot (Tone w freq amp dec slide lp) = do
  let v k x = pokeElemOff (sV s) (slot * voiceFields + k) x
  v 0 0
  v 1 (freq / rate)
  v 2 (powf slide (1 / rate))
  v 3 amp
  v 4 (expf ((-1) / (dec * rate)))
  v 5 lp
  v 6 0
  pokeElemOff (sWave s) (slot * 2) (fromIntegral (fromEnum w))
  pokeElemOff (sWave s) (slot * 2 + 1) 0x1234567

-- | Plays an effect on the voices the music does not use.
play :: Synth -> Sfx -> IO ()
play s k = forM_ (tones k) $ \t -> do
  q <- readIORef (sSeq s)
  writeIORef (sSeq s) q {qNext = qNext q + 1}
  start s (6 + qNext q `rem` 14) t

tones :: Sfx -> [Tone]
tones k = case k of
  SfxShot -> [Tone Square 880 0.05 0.03 0.001 0.5]
  SfxLaser -> [Tone Saw 1400 0.05 0.05 0.002 0.6]
  SfxBoom -> [Tone Noise 5000 0.26 0.12 0.05 0.16, Tone Triangle 130 0.30 0.10 0.02 1]
  SfxBigBoom -> [Tone Noise 4200 0.42 0.45 0.2 0.10, Tone Triangle 90 0.42 0.35 0.1 1, Tone Noise 9000 0.16 0.10 0.1 0.4]
  SfxHit -> [Tone Noise 9000 0.09 0.025 0.1 0.5]
  SfxClick -> [Tone Square 620 0.05 0.015 1 0.4]
  SfxCash -> [Tone Square 988 0.07 0.05 1 0.5, Tone Square 1319 0.07 0.16 1 0.5]
  SfxAlarm -> [Tone Saw 440 0.12 0.35 2.2 0.3, Tone Saw 443 0.12 0.35 2.2 0.3]
  SfxPower -> [Tone Triangle 520 0.20 0.18 6 1, Tone Square 260 0.05 0.18 6 0.4]
  SfxRifle -> [Tone Noise 11000 0.34 0.035 0.02 0.55, Tone Noise 3500 0.22 0.14 0.05 0.18, Tone Triangle 170 0.26 0.04 0.01 1]
  SfxStep -> [Tone Noise 2600 0.05 0.018 0.1 0.25]
  SfxHurt -> [Tone Saw 210 0.16 0.09 0.15 0.25]
  SfxReload -> [Tone Noise 7000 0.10 0.012 0.5 0.6, Tone Square 190 0.05 0.03 0.5 0.4]
  SfxRocket -> [Tone Noise 1800 0.14 0.22 4 0.3]

-- Songs: chord roots per bar, whether the chord is minor, drum and bass rhythms, a lead line in
-- scale steps (99 rests), and the samples per sixteenth.

-- | A constant table, indexed from zero.
table :: [Int] -> UArray Int Int
table xs = listArray (0, length xs - 1) xs

roots, minor, lead, speed :: UArray Int Int
roots =
  table
    [ 45, 45, 41, 43, 45, 45, 48, 43
    , 50, 50, 46, 48, 50, 53, 48, 45
    , 40, 40, 43, 38, 40, 40, 36, 38
    , 38, 38, 41, 36, 38, 45, 34, 36
    ]
minor =
  table
    [ 1, 1, 0, 0, 1, 1, 0, 0
    , 1, 1, 0, 0, 1, 0, 0, 1
    , 1, 1, 0, 0, 1, 1, 0, 0
    , 1, 1, 0, 0, 1, 1, 0, 0
    ]
lead =
  table
    [ 12, 99, 99, 15, 99, 14, 99, 12, 99, 99, 7, 99, 10, 99, 99, 99
    , 12, 15, 19, 99, 17, 99, 15, 14, 12, 99, 19, 99, 22, 19, 17, 15
    , 0, 99, 99, 99, 99, 99, 3, 99, 99, 99, 99, 99, 7, 99, 6, 99
    , 12, 99, 12, 99, 10, 99, 12, 99, 15, 99, 14, 99, 10, 99, 7, 99
    ]
speed = table [2900, 2250, 3900, 2500]

beats :: String -> UArray Int Bool
beats xs = listArray (0, 63) (map (== 'x') xs)

bass, kick, snare, hats :: UArray Int Bool
bass = beats "x..x..x.x..x..x.x.xxx.xxx.xxx.xxx.......x.....x.x...x...x...x.x."
kick = beats "x.......x.x.....x...x...x...x.x.x...............x..x..x.x..x..x."
snare = beats "....x.......x.......x.......x..x............x.......x..x....x..x"
hats = beats "x.x.x.x.x.x.x.xxx.xxx.xxx.xxx.xxx...x...x...x...x.x.x.x.x.x.x.x."

hz :: Int -> Float
hz note = 440 * exp2f (i2f (note - 69) / 12)

-- | Starts whatever the song plays on this sixteenth.
row :: Synth -> Song -> Int -> IO ()
row s song pos = do
  when (bass ! p) $ start s 0 (Tone Saw (hz (r - 12 + if step `rem` 8 == 6 then 12 else 0)) 0.17 0.16 1 0.13)
  when (song /= BattleTheme || step `rem` 4 == 0) $ start s 1 (Tone Square (hz (r + 12 + arp)) (if song == FlightTheme then 0.045 else 0.035) 0.09 1 0.35)
  when (l < 99 && (phrase /= 0 || song == TitleTheme) && (even barNo || phrase > 1)) $ do
    let n = r + l + if phrase == 3 then 12 else 0
    start s 2 $ if song == BattleTheme then Tone Triangle (hz n) 0.12 0.7 1 0.4 else Tone Square (hz n) 0.06 0.22 1 0.4
  when (kick ! p) $ start s 3 (Tone Triangle 150 0.36 0.07 0.002 1)
  when (snare ! p) $ start s 4 (Tone Noise 7000 0.13 0.06 0.5 0.45)
  when (hats ! p) $ start s 5 (Tone Noise 11025 0.03 (if step `rem` 4 == 2 then 0.05 else 0.015) 1 0.95)
  where
    k = fromEnum song
    step = pos `rem` 16
    barNo = pos `quot` 16 `rem` 8
    phrase = pos `quot` 128 `rem` 4
    p = k * 16 + step
    r = roots ! (k * 8 + barNo)
    third = if minor ! (k * 8 + barNo) == 1 then 3 else 4
    arp = [0, third, 7, 12] !! (step `rem` 4)
    l = lead ! p

setSong :: Synth -> Song -> IO ()
setSong s k = modifyIORef' (sSeq s) $ \q -> if qSong q == Just k then q else q {qSong = Just k, qPos = 0, qLeft = 0}

toggleMusic :: Synth -> IO ()
toggleMusic s = modifyIORef' (sSeq s) $ \q -> q {qMusic = not (qMusic q)}

-- | Renders n mono samples into the buffer.
render :: Synth -> Ptr Int16 -> Int -> IO ()
render s out n = forM_ [0 .. n - 1] $ \i -> do
  q0 <- readIORef (sSeq s)
  q <- case qSong q0 of
    Just song | qMusic q0 ->
      if qLeft q0 <= 0
        then do
          row s song (qPos q0)
          pure q0 {qPos = qPos q0 + 1, qLeft = speed ! fromEnum song - 1}
        else pure q0 {qLeft = qLeft q0 - 1}
    _ -> pure q0
  let voicesFrom !v !dry !wet
        | v == voices = pure (dry, wet)
        | otherwise = do
            y <- voice v
            voicesFrom (v + 1) (dry + y) (if v == 1 || v == 2 then wet + y else wet)
  (dry, wet) <- voicesFrom 0 0 0
  let ei = qEcho q
  e <- peekElemOff (sEcho s) ei
  pokeElemOff (sEcho s) ei (wet + e * 0.42)
  writeIORef (sSeq s) $! q {qEcho = (ei + 1) `rem` echoLen}
  let !x = dry + e * 0.5
      !y = x / (1 + abs x * 0.6) -- soft clip
  pokeElemOff out i (fromIntegral (trunc (min (max y (-0.98)) 0.98 * 30000)))
  where
    voice v = do
      let p = sV s `plusPtr` (v * voiceFields * 4) :: Ptr Float
          w = sWave s `plusPtr` (v * 8) :: Ptr Word32
      amp <- peekElemOff p 3
      if amp <= 0.0004
        then pure 0
        else do
          ph0 <- peekElemOff p 0
          step <- peekElemOff p 1
          slide <- peekElemOff p 2
          dec <- peekElemOff p 4
          lp <- peekElemOff p 5
          st0 <- peekElemOff p 6
          wave <- peekElemOff w 0
          nz0 <- peekElemOff w 1
          let !ph1 = ph0 + step
              !wrapped = ph1 >= 1
              !ph = if wrapped then ph1 - i2f (floorI ph1) else ph1
              !nz = if wrapped then nz0 * 1664525 + 1013904223 else nz0
              !o = case wave of
                0 -> if ph < 0.5 then 1 else -1
                1 -> ph * 2 - 1
                2 -> abs (ph * 4 - 2) - 1
                _ -> i2f (fromIntegral ((nz `unsafeShiftR` 16) .&. 0xffff)) / 32768 - 1
              !st = st0 + (o - st0) * lp
          pokeElemOff p 0 ph
          pokeElemOff p 6 st
          pokeElemOff p 3 (amp * dec)
          pokeElemOff p 1 (step * slide)
          pokeElemOff w 1 nz
          pure $! st * amp
