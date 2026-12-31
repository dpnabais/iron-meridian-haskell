-- | Checks of the rules, the AI's ground, save files and sound. Run with @runghc@ or @cabal test@.
module Main (main) where

import Control.Exception
import Control.Monad
import Control.Monad.State.Strict
import Data.Array.Unboxed
import Data.IORef
import Data.Int
import Data.List (nub)
import Data.Maybe
import qualified Data.Sequence as Seq
import Foreign.Marshal.Array
import Iron.Draw.Art
import Iron.Draw.Canvas
import Iron.Draw.TacView (tileAt)
import Iron.Rules.Air
import Iron.Rules.Data
import Iron.Rules.Game
import Iron.Rules.Input
import Iron.Rules.Save
import Iron.Rules.Tac
import Iron.Rules.Types
import Iron.System.Audio
import Iron.System.Plat
import System.Directory
import System.Exit
import System.FilePath

main :: IO ()
main = do
  results <- forM tests $ \(name, body) -> do
    r <- try body
    case r of
      Right () -> True <$ putStrLn ("ok    " ++ name)
      Left e -> False <$ putStrLn ("FAIL  " ++ name ++ "\n      " ++ takeWhile (/= '\n') (show (e :: SomeException)))
  putStrLn (show (length (filter id results)) ++ " of " ++ show (length results) ++ " passed")
  unless (and results) exitFailure

check :: String -> Bool -> IO ()
check what ok = unless ok (throwIO (userError what))

testUnit :: Team -> Int -> Int -> Int -> Unit
testUnit team x y wpn = (enlist 0 (newMerc 0)) {uTeam = team, uX = x, uY = y, uWpn = wpn, uMrk = 80, uAmmo = 5, uAp = 30, uSeen = True}

arena :: Unit -> Unit -> Tac
arena a b = newTac {tUnits = Seq.fromList [a, b], tCombat = True, tSel = 0}

withObj :: [((Int, Int), Int)] -> Tac -> Tac
withObj os t = t {tObj = tObj t // [(cell x y, o) | ((x, y), o) <- os]}

campaign :: Int -> Campaign a -> Game
campaign level m = execState (startCampaign level >> m) (newGame 3)

noKeys, firing :: Input
noKeys = inputFromKeys (listArray (0, 63) (repeat 0))
firing = inputFromKeys (listArray (0, 63) [if k == kSpace then 1 else 0 | k <- [0 .. 63]])

tests :: [(String, IO ())]
tests =
  [ ( "walls block sight, glass does not, and sight is mutual"
    , do
        let t = arena (testUnit Mercs 5 5 4) (testUnit Regime 11 5 4)
            over o = los (withObj [((8, 5), o)] t) 5 5 11 5
            town = execState (buildTac 't' 99) newTac
        check "open" (over oNone == Just 0)
        check "wall" (isNothing (over oWall))
        check "window" (over oWindow == Just 0)
        check "same tile" (los t 5 5 5 5 == Just 0)
        check "mutual" $
          and
            [ isNothing (los town xa ya xb yb) == isNothing (los town xb yb xa ya)
            | a <- [0 .. 59], b <- [0 .. 59]
            , let (xa, ya) = (a * 7 `rem` mapN, a * 11 `rem` mapN)
                  (xb, yb) = (b * 5 `rem` mapN, b * 17 `rem` mapN)
            ]
    )
  , ( "cover, crouching, aim and range move the odds the right way"
    , do
        let a = testUnit Mercs 5 5 4
            b = testUnit Regime 13 5 4
            t = arena a b
            open = chance t a b 0 0 False
            crate = withObj [((12, 5), oCrate)] t
            behind = chance crate a b 0 0 False
        check "aim" (chance t a b 2 0 False > open)
        check "head" (chance t a b 0 1 False < open)
        check "burst" (chance t a b 0 0 True < open)
        check "range" (chance t a b {uX = 20} 0 0 False < open)
        check "cover" (behind < open)
        check "crouch" (chance crate a b {uCrouch = True} 0 0 False < behind)
        -- the crate is no help against someone on the other side
        check "flank" (cover crate (20, 5) (13, 5) True == 0)
    )
  , ( "shooting spends ammunition and action points and can kill"
    , do
        let t0 = arena (testUnit Mercs 5 5 7) (testUnit Regime 12 5 0)
            (fired, t1) = runState (shoot 0 1 0 0 False False) t0
            volley = do
              modify' $ \t -> t {tUnits = adjustS (\u -> u {uAp = 30, uAmmo = 5}) 0 (tUnits t)}
              standing <- gets (uAlive . (`unit` 1))
              when standing $ void (shoot 0 1 3 0 False False)
            t2 = execState (replicateM_ 40 volley) t1 {tUnits = adjustS (\u -> u {uHp = 1}) 1 (tUnits t1)}
            spent = t2 {tUnits = adjustS (\u -> u {uAp = 0}) 0 (tUnits t2)}
        check "fires" fired
        check "ammo" (uAmmo (unit t1 0) == 4)
        check "ap" (uAp (unit t1 0) == 30 - wAp (weapon 7))
        check "kill" (not (uAlive (unit t2 1)) && uKills (unit t2 0) == 1)
        check "no ap, no shot" (not (evalState (shoot 0 1 0 0 False False) spent))
    )
  , ( "medkits heal only wounded neighbours on our side"
    , do
        let near = arena (testUnit Mercs 5 5 0) (testUnit Mercs 6 5 0)
            hurt t = t {tUnits = adjustS (\u -> u {uHp = 20}) 1 (tUnits t)}
            far t = t {tUnits = adjustS (\u -> u {uX = 9}) 1 (tUnits t)}
            foe t = t {tUnits = adjustS (\u -> u {uTeam = Regime}) 1 (tUnits t)}
            (ok, after) = runState (heal 0 1) (hurt near)
        check "healthy" (not (evalState (heal 0 1) near))
        check "heals" (ok && uHp (unit after 1) > 20)
        check "far" (not (evalState (heal 0 1) (far (hurt near))))
        check "foe" (not (evalState (heal 0 1) (foe (hurt near))))
    )
  , ( "movement costs action points and cannot cross walls"
    , do
        let t = withObj [((8, y), oWall) | y <- [0 .. mapN - 1]] (arena (testUnit Mercs 5 5 0) (testUnit Regime 20 20 0))
            walk = do
              replan
              through <- go 12 5
              near <- go 7 5
              replicateM_ 60 stepTac
              pure (through, near)
            ((through, near), end) = runState walk t
        check "wall" (not through)
        check "floor" near
        check "arrives" (uX (unit end 0) == 7 && uAp (unit end 0) == 26)
    )
  , ( "every sector builds a fair battlefield"
    , forM_ (filter ((/= '~') . sectorKind) sectors) $ \s -> forM_ [0 .. 3] $ \side -> do
        let t = flip execState newTac $ do
              buildTac (sectorKind s) (fromIntegral (s * 7919 + 13))
              deploy [enlist m (newMerc m) | m <- [0 .. 7]] 16 6 8 side (side == 1) False
            spots = [(uX u, uY u) | u <- unitList t]
        check (sectorName s ++ ": everyone deploys") (length spots == 8 + 16 + 6)
        check (sectorName s ++ ": nobody in a wall or in water") $
          and [not (solid (tObj t ! cell x y)) && tGround t ! cell x y /= gWater | (x, y) <- spots]
        check (sectorName s ++ ": nobody shares a tile") (length (nub spots) == length spots)
    )
  , ( "a campaign survives being saved and loaded"
    , do
        let g = campaign 2 $ do
              _ <- hire 0
              modify' $ \h -> h {gCash = 4321}
              onSector 17 (\q -> q {sOurs = True})
            words' = pack g
            other = campaign 0 (pure ())
        check "length" (length words' == saveLength)
        h <- maybe (throwIO (userError "did not load")) pure (unpack words' other)
        check "contents" (gCash h == 4321 && gLevel h == 2 && sOurs (sector h 17) && mState (merc h 0) == Hired)
        check "stable" (pack h == words')
        check "tampering" (isNothing (unpack (take 2 words' ++ [999999] ++ drop 3 words') other))
        check "truncated" (isNothing (unpack (take 50 words') other))
        check "empty" (isNothing (unpack [] other))
    )
  , ( "save files are written whole and damaged ones are ignored"
    , do
        tmp <- getTemporaryDirectory
        let dir = tmp </> "iron-meridian-test"
            file = dir </> "deep" </> "save.dat"
            words' = [1, -2, 2147483647, -2147483648, 0]
        saved <- fileSave file words'
        back <- fileLoad file
        again <- fileSave file [7]
        replaced <- fileLoad file
        writeFile file "nonsense"
        damaged <- fileLoad file
        missing <- fileLoad (dir </> "none.dat")
        removeFile file
        removeDirectory (dir </> "deep")
        removeDirectory dir
        check "round trip" (saved && back == words')
        check "replace" (again && replaced == [7])
        check "damaged" (null damaged && null missing)
    )
  , ( "money: hiring, midnight pay and unpaid soldiers"
    , do
        let g = campaign 1 (hire 0)
            again = evalState (hire 0) g
            midnight h cash own = execState (pass 1) g {gHour = h, gCash = cash, gSect = adjustS (\q -> q {sOurs = own, sMilitia = 8}) 10 (gSect g)}
            paid = midnight 23 1000 True
            broke = midnight 47 0 False
        check "fee" (gCash g == 5500 - pay 0 * 3)
        check "once" (not again)
        check "midnight" (gCash paid == 1000 + sectorIncome 10 - pay 0)
        check "walk out" (gCash broke == 0 && teamSize broke == 0)
    )
  , ( "the capital can be reached from the beach"
    , do
        let grow seen = let more = nub (seen ++ concatMap neighbours seen) in if length more == length seen then seen else grow more
            land = grow [home]
        check "reach" (capital `elem` land && length land == 35)
        check "ends" (sectorKind capital == 'C' && sectorKind home == 'H')
    )
  , ( "the Citadel rebuilds its guard"
    , do
        let g = campaign 1 (hire 0 >> onSector capital (\q -> q {sFoes = 4}) >> modify' (\h -> h {gHour = 23}) >> pass 1)
        check "three more" (sFoes (sector g capital) == 7)
    )
  , ( "tile picking matches where tiles are drawn"
    , check "all tiles" $
        and [tileAt newTac ((x - y) * 16 + 340) ((x + y) * 8 + 150 + 8) == (x, y) | y <- [0 .. mapN - 1], x <- [0 .. mapN - 1]]
    )
  , ( "a flight can be won and lost"
    , do
        let fly i = execState (replicateM_ 9000 (gets aPhase >>= \p -> when (p < Won) (stepAir i)))
            weak = beginAir newShip 'f' 8 False 3
            strong = beginAir newShip {pGun = 1, pGunLv = 5, pPod = 2, pShield = 5, pGen = 5, pArmor = 5} 'f' 0 True 3
        check "lost" (aPhase (fly noKeys weak) == Lost)
        check "won" (aPhase (fly firing strong) == Won)
    )
  , ( "sound stays in range and every song plays"
    , forM_ [0 .. 3] $ \k -> do
        s <- newSynth
        setSong s k
        forM_ [minBound .. maxBound] (play s)
        loudest <- newIORef (0 :: Int)
        allocaArray 22050 $ \p -> do
          render s p 22050
          xs <- peekArray 22050 p :: IO [Int16]
          writeIORef loudest (maximum (map (abs . fromIntegral) xs))
        loud <- readIORef loudest
        check ("song " ++ show k ++ " peaks at " ++ show loud) (loud > 2000 && loud < 32000)
    )
  , ( "a downed merc is saved by victory and lost in defeat"
    , forM_ [True, False] $ \won -> do
        let g = campaign 1 $ do
              _ <- hire 0
              m <- gets (`merc` 0)
              modify' $ \h ->
                h
                  { gOp = Op 17 home Assault 1 False
                  , gTac = newTac {tUnits = Seq.singleton (enlist 0 m) {uAlive = False, uHp = -5}, tDone = if won then Victory else Defeat}
                  }
              finishGround
        check "merc" ((mState (merc g 0) == Hired) == won)
        check "sector" (sOurs (sector g 17) == won)
    )
  , ( "long text wraps inside its box"
    , forM_ [0 .. mercCount - 1] $ \m -> do
        let ls = splitLines 37 (dBio (mercDef m))
        check "width" (all ((<= 37) . length) ls)
        check "nothing lost" (unwords ls == dBio (mercDef m))
    )
  ]
