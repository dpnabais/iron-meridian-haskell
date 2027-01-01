-- | Checks of the rules, the AI's ground, save files and sound. Run with @runghc@ or @cabal test@.
module Main (main) where

import Control.Exception
import Control.Monad
import Control.Monad.State.Strict
import Data.Array.Storable
import Data.List (isPrefixOf, nub)
import Data.Maybe
import qualified Data.Sequence as Seq
import Iron.Draw.Canvas (splitLines)
import Iron.Draw.TacView (tileAt)
import Iron.Rules.Air
import Iron.Rules.Data
import Iron.Rules.Game
import Iron.Rules.Grid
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

testUnit :: Team -> Int -> Int -> Weapon -> Unit
testUnit team x y wpn = (enlist (MercId 0) (newMerc (MercId 0))) {uTeam = team, uX = x, uY = y, uWpn = wpn, uMrk = 80, uAmmo = 5, uAp = 30, uSeen = True}

-- | The two people in an arena.
shooter, victim :: UnitId
shooter = UnitId 0
victim = UnitId 1

arena :: Unit -> Unit -> Tac
arena a b = newTac {tUnits = Seq.fromList [a, b], tCombat = True, tSel = Just (UnitId 0)}

withObj :: [((Int, Int), Object)] -> Tac -> Tac
withObj os t = t {tObj = foldl' (\g ((x, y), o) -> setAt (cell x y) o g) (tObj t) os}

campaign :: Difficulty -> Campaign a -> Game
campaign level m = execState (startCampaign level >> m) (newGame 3)

noKeys, firing :: Input
noKeys = inputFrom (const Up) (0, 0) 0
firing = inputFrom (\k -> if k == kSpace then Held else Up) (0, 0) 0

-- | A line of code without its comment.
uncomment :: String -> String
uncomment l = case l of
  '-' : '-' : _ -> ""
  c : cs -> c : uncomment cs
  [] -> ""

-- | Every Haskell file below a folder.
sources :: FilePath -> IO [FilePath]
sources dir = do
  names <- listDirectory dir
  concat <$> forM names (\n -> do
    let path = dir </> n
    isDir <- doesDirectoryExist path
    if isDir then sources path else pure [path | takeExtension n == ".hs"])

tests :: [(String, IO ())]
tests =
  [ ( "walls block sight, glass does not, and sight is mutual"
    , do
        let t = arena (testUnit Mercs 5 5 AK7) (testUnit Regime 11 5 AK7)
            over o = los (withObj [((8, 5), o)] t) 5 5 11 5
            town = execState (buildTac Town 99) newTac
        check "open" (over Empty == Just 0)
        check "wall" (isNothing (over Wall))
        check "window" (over Window == Just 0)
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
        let a = testUnit Mercs 5 5 AK7
            b = testUnit Regime 13 5 AK7
            t = arena a b
            open = chance t a b snapShot
            crate = withObj [((12, 5), Crate)] t
            behind = chance crate a b snapShot
        check "aim" (chance t a b snapShot {aimExtra = 2} > open)
        check "head" (chance t a b snapShot {aimZone = Head} < open)
        check "burst" (chance t a b snapShot {aimBurst = True} < open)
        check "range" (chance t a b {uX = 20} snapShot < open)
        check "cover" (behind < open)
        check "crouch" (chance crate a b {uCrouch = True} snapShot < behind)
        -- the crate is no help against someone on the other side
        check "flank" (cover crate (20, 5) (13, 5) True == 0)
    )
  , ( "shooting spends ammunition and action points and can kill"
    , do
        let t0 = arena (testUnit Mercs 5 5 Longbow) (testUnit Regime 12 5 Marlin)
            (fired, t1) = runState (shoot shooter victim snapShot Chosen) t0
            volley = do
              modify' $ \t -> t {tUnits = adjustS (\u -> u {uAp = 30, uAmmo = 5}) 0 (tUnits t)}
              standing <- gets (uAlive . (`unit` victim))
              when standing $ void (shoot shooter victim snapShot {aimExtra = 3} Chosen)
            t2 = execState (replicateM_ 40 volley) t1 {tUnits = adjustS (\u -> u {uHp = 1}) 1 (tUnits t1)}
            spent = t2 {tUnits = adjustS (\u -> u {uAp = 0}) 0 (tUnits t2)}
        check "fires" fired
        check "ammo" (uAmmo (unit t1 shooter) == 4)
        check "ap" (uAp (unit t1 shooter) == 30 - wAp (weapon Longbow))
        check "kill" (not (uAlive (unit t2 victim)) && uKills (unit t2 shooter) == 1)
        check "no ap, no shot" (not (evalState (shoot shooter victim snapShot Chosen) spent))
    )
  , ( "medkits heal only wounded neighbours on our side"
    , do
        let near = arena (testUnit Mercs 5 5 Marlin) (testUnit Mercs 6 5 Marlin)
            hurt t = t {tUnits = adjustS (\u -> u {uHp = 20}) 1 (tUnits t)}
            far t = t {tUnits = adjustS (\u -> u {uX = 9}) 1 (tUnits t)}
            foe t = t {tUnits = adjustS (\u -> u {uTeam = Regime}) 1 (tUnits t)}
            (ok, after) = runState (heal shooter victim) (hurt near)
        check "healthy" (not (evalState (heal shooter victim) near))
        check "heals" (ok && uHp (unit after victim) > 20)
        check "far" (not (evalState (heal shooter victim) (far (hurt near))))
        check "foe" (not (evalState (heal shooter victim) (foe (hurt near))))
    )
  , ( "movement costs action points and cannot cross walls"
    , do
        let t = withObj [((8, y), Wall) | y <- [0 .. mapN - 1]] (arena (testUnit Mercs 5 5 Marlin) (testUnit Regime 20 20 Marlin))
            walk = do
              replan
              through <- go 12 5
              near <- go 7 5
              replicateM_ 60 stepTac
              pure (through, near)
            ((through, near), end) = runState walk t
        check "wall" (not through)
        check "floor" near
        check "arrives" (uX (unit end shooter) == 7 && uAp (unit end shooter) == 26)
    )
  , ( "every sector builds a fair battlefield"
    , forM_ (filter ((/= Sea) . sectorKind) sectors) $ \s -> forM_ every $ \edge -> do
        let t = flip execState newTac $ do
              buildTac (sectorKind s) (terrainSeed s)
              deploy Deployment {dSquad = [enlist m (newMerc m) | m <- take 8 mercIds], dFoes = 16, dMilitia = 6, dHard = 8, dEdge = edge, dDefend = edge == FromEast, dNight = False}
            spots = [(uX u, uY u) | u <- unitList t]
        check (sectorName s ++ ": everyone deploys") (length spots == 8 + 16 + 6)
        check (sectorName s ++ ": nobody in a wall or in water") $
          and [not (solid (gridAt (tObj t) (cell x y))) && gridAt (tGround t) (cell x y) /= Water | (x, y) <- spots]
        check (sectorName s ++ ": nobody shares a tile") (length (nub spots) == length spots)
    )
  , ( "a campaign survives being saved and loaded"
    , do
        let g = campaign Hard $ do
              _ <- hire (MercId 0)
              modify' $ \h -> h {gCash = 4321}
              onSector (sectorAt 1 2) (\q -> q {sOurs = True})
            words' = pack g
            other = campaign Easy (pure ())
        check "length" (length words' == saveLength)
        h <- maybe (throwIO (userError "did not load")) pure (unpack words' other)
        check "contents" (gCash h == 4321 && gLevel h == Hard && sOurs (sector h (sectorAt 1 2)) && mState (merc h (MercId 0)) == Hired)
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
        let g = campaign Normal (hire (MercId 0))
            again = evalState (hire (MercId 0)) g
            midnight h cash own = execState (pass 1) g {gHour = h, gCash = cash, gSect = adjustS (\q -> q {sOurs = own, sMilitia = 8}) 10 (gSect g)}
            paid = midnight 23 1000 True
            broke = midnight 47 0 False
        check "fee" (gCash g == 5500 - pay (MercId 0) * 3)
        check "once" (not again)
        check "midnight" (gCash paid == 1000 + sectorIncome (SectorId 10) - pay (MercId 0))
        check "walk out" (gCash broke == 0 && teamSize broke == 0)
    )
  , ( "the capital can be reached from the beach"
    , do
        let grow seen = let more = nub (seen ++ concatMap neighbours seen) in if length more == length seen then seen else grow more
            land = grow [home]
        check "reach" (capital `elem` land && length land == 35)
        check "ends" (sectorKind capital == Capital && sectorKind home == Beachhead)
    )
  , ( "the Citadel rebuilds its guard"
    , do
        let g = campaign Normal (hire (MercId 0) >> onSector capital (\q -> q {sFoes = 4}) >> modify' (\h -> h {gHour = 23}) >> pass 1)
        check "three more" (sFoes (sector g capital) == 7)
    )
  , ( "tile picking matches where tiles are drawn"
    , check "all tiles" $
        and [tileAt newTac ((x - y) * 16 + 340) ((x + y) * 8 + 150 + 8) == (x, y) | (x, y) <- tiles]
    )
  , ( "a flight can be won and lost"
    , do
        let fly i = execState (replicateM_ 9000 (gets aPhase >>= \p -> when (p < Won) (stepAir i)))
            weak = beginAir newShip Farmland 8 False 3
            strong = beginAir newShip {pGun = ScatterVulcan, pGunLv = 5, pPod = HomingDarts, pShield = 5, pGen = 5, pArmor = 5} Farmland 0 True 3
        check "lost" (aPhase (fly noKeys weak) == Lost)
        check "won" (aPhase (fly firing strong) == Won)
    )
  , ( "sound stays in range and every song plays"
    , forM_ every $ \k -> do
        s <- newSynth
        setSong s k
        forM_ [minBound .. maxBound] (play s)
        buffer <- newArray (0, 22049) 0
        render s buffer 22050
        loud <- maximum . map (abs . fromIntegral) <$> getElems buffer :: IO Int
        check ("song " ++ show k ++ " peaks at " ++ show loud) (loud > 2000 && loud < 32000)
    )
  , ( "a downed merc is saved by victory and lost in defeat"
    , forM_ [True, False] $ \won -> do
        let g = campaign Normal $ do
              _ <- hire (MercId 0)
              m <- gets (`merc` MercId 0)
              modify' $ \h ->
                h
                  { gOp = Op (sectorAt 1 2) home Assault 1 False
                  , gTac = newTac {tUnits = Seq.singleton (enlist (MercId 0) m) {uAlive = False, uHp = -5}, tDone = if won then Victory else Defeat}
                  }
              finishGround
        check "merc" ((mState (merc g (MercId 0)) == Hired) == won)
        check "sector" (sOurs (sector g (sectorAt 1 2)) == won)
    )
  , ( "every module keeps to its layer"
    , do
        files <- sources "src/Iron"
        forM_ files $ \file -> do
          code <- lines <$> readFile file
          let layer = takeWhile (/= '/') (drop (length "src/Iron/") file)
              imports = [name | l <- code, "import " `isPrefixOf` l, name <- take 1 (filter (/= "qualified") (drop 1 (words l)))]
              from wanted = [i | i <- imports, any (`isPrefixOf` i) wanted]
              none what found = check (file ++ " may not use " ++ what ++ ": " ++ show found) (null found)
              rawMemory = ["Foreign", "Data.Array.Base", "Data.Array.Storable", "System.", "GHC."]
              io = [l | l <- code, "IO" `elem` words (map (\c -> if c `elem` "()[]," then ' ' else c) (uncomment l))]
          case layer of
            "Base" -> none "other layers" (from ["Iron.Rules", "Iron.Draw", "Iron.System"])
            "Rules" -> none "drawing or the system" (from ["Iron.Draw", "Iron.System"])
            "Draw" -> none "the system" (from ["Iron.System"])
            "System" -> pure ()
            _ -> check (file ++ " belongs to no layer") False
          unless (layer == "System" || file == "src/Iron/Draw/Pixels.hs") $ do
            none "raw memory or the system" (from rawMemory)
            none "IO" io
          unless (layer == "System" || file == "src/Iron/Base/Maths.hs") $
            none "foreign functions" [l | l <- code, "foreign " `isPrefixOf` l]
          -- the flight and the ground battle know neither each other nor the campaign around them
          when ("src/Iron/Rules/Tac" `isPrefixOf` file) $ none "the flight or the campaign" (from ["Iron.Rules.Air", "Iron.Rules.Game"])
          when (file == "src/Iron/Rules/Air.hs") $ none "the battle or the campaign" (from ["Iron.Rules.Tac", "Iron.Rules.Game"])
          -- the frame itself is only handed out to the shapes and the main loop
          unless (layer == "System" || file == "src/Iron/Draw/Canvas.hs") $
            none "the picture's memory" (from ["Iron.Draw.Pixels"])
    )
  , ( "long text wraps inside its box"
    , forM_ mercIds $ \m -> do
        let ls = splitLines 37 (dBio (mercDef m))
        check "width" (all ((<= 37) . length) ls)
        check "nothing lost" (unwords ls == dBio (mercDef m))
    )
  ]
