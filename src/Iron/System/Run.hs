-- | The main loop: input, one frame of the game, sound, picture.
module Iron.System.Run (run) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Array.Storable
import Data.Foldable
import Data.IORef
import Data.Maybe
import qualified Data.Sequence as Seq
import Iron.Draw.Art
import Iron.Draw.Canvas (bigC)
import Iron.Draw.Pixels (newCanvas, pixels, runPaint)
import Iron.Draw.Screen
import Iron.Draw.Screens
import Iron.Rules.Air
import Iron.Rules.Bot
import Iron.Rules.Game
import Iron.Rules.Input
import Iron.Rules.Save
import Iron.Rules.Tac
import Iron.Rules.Types
import Iron.System.Audio
import Iron.System.Plat

-- | The most samples ever rendered at once.
soundBuffer :: Int
soundBuffer = 4096

run :: Plat -> IO ()
run plat = do
  c <- newCanvas
  -- show something while the art is being modelled
  runPaint $ bigC c 320 160 "IRON MERIDIAN" 4 0xffe0a0 0xa04010
  platPresent plat (pixels c)
  let !art = newArt
  synth <- newSynth
  pcm <- newArray (0, soundBuffer - 1) 0
  seed <- platSeed plat
  bot <- platBot plat
  saved <- platLoad plat
  let !g0 = (newGame seed) {gBot = lookup (bot `rem` 10) (zip [1 ..] every), gBlind = bot >= 10}
  shown <- newIORef Nothing
  let loop !g = do
        polled <- platPoll plat
        case polled of
          Just input | not (gQuit g) -> frame' g input >>= loop
          _ -> pure ()
      frame' g i0 = do
        let (i, g1) = if isJust (gBot g) then runState (botStep i0) g else (i0, g)
        when (hit i kF11) $ platToggleFull plat
        when (hit i (letter 'M')) $ toggleMusic synth
        g2 <- runPaint (runScreen (drawScreen (View art c i)) g1 {gT = gT g1 + 1}) >>= load >>= store
        changed g2
        let sounds = toList (gSnd g2) ++ toList (tSnd (gTac g2))
        forM_ sounds (play synth)
        n <- if gBlind g2 then pure 0 else min soundBuffer <$> platAudioNeed plat
        when (n > 0) $ render synth pcm n >> withStorableArray pcm (\p -> platAudioPush plat p n)
        platPresent plat (pixels c)
        pure $! if null sounds then g2 else g2 {gSnd = Seq.empty, gTac = (gTac g2) {tSnd = Seq.empty}}
      load g
        | gWantLoad g = do
            ws <- platLoad plat
            pure (fromMaybe g {gHasSave = False, gMode = MTitle, gWantLoad = False} (unpack ws g {gWantLoad = False}))
        | otherwise = pure g
      store g
        | gWantSave g && not (Seq.null (gMercs g)) = do
            ok <- platSave plat (pack g)
            let g' = g {gWantSave = False}
            if ok then pure g' {gHasSave = True} else execStateT (say "The campaign could not be saved.") g'
        | otherwise = pure g {gWantSave = False}
      -- picks the music and reports progress when the screen changes
      changed g = do
        before <- readIORef shown
        when (before /= Just (gMode g)) $ do
          writeIORef shown (Just (gMode g))
          let mode = gMode g
              o = gOp g
              t = gTac g
              note = platNote plat
          note (fromEnum mode) (gHour g) (held g)
          when (mode == MGround || oKind o == AirRaid) $
            note (200 + fromEnum (aPhase (gAir g))) (fromEnum (oByAir o)) (threat g (oSec o))
          when (mode == MReport) $
            note (100 + fromEnum (oKind o) * 10 + fromEnum (tDone t)) (mercsLeft t * 100 + foesLeft t) (gCash g)
          setSong synth $ case mode of
            MAir -> FlightTheme
            MGround -> BattleTheme
            MTitle -> TitleTheme
            MWon -> TitleTheme
            _ -> CampaignTheme
  loop g0 {gHasSave = isJust (unpack saved g0)}
