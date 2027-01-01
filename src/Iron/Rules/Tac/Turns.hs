-- | Whose turn it is, how the computer's sides think, and the clock that drives the battle.
module Iron.Rules.Tac.Turns (endTurn, stepTac, botAct, foesLeft, mercsLeft) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Foldable
import qualified Data.Sequence as Seq
import Iron.Base.Maths
import Iron.Base.Rng
import Iron.Rules.Data
import Iron.Rules.Grid
import Iron.Rules.Tac.State
import Iron.Rules.Tac.Sight
import Iron.Rules.Tac.Orders
import Iron.Rules.Types

countTeam :: Team -> Tac -> Int
countTeam k t = length (filter (\u -> uAlive u && uTeam u == k) (unitList t))

foesLeft, mercsLeft :: Tac -> Int
foesLeft = countTeam Regime
mercsLeft = countTeam Mercs

endTurn :: Battle ()
endTurn = do
  t <- get
  when (tTurn t == Mercs && tDone t == Fighting && tMover t == Nothing && tWait t <= 0 && tCombat t) $ do
    put t {tAct = Shooting, tTurn = Militia, tCur = Just (UnitId 0), tTries = 0}
    refresh Militia

-- | New action points for a side; a few saved ones carry over.
refresh :: Team -> Battle ()
refresh k = modify' $ \t -> t {tUnits = mapS (\u -> if uTeam u == k && uAlive u then u {uAp = maxAp u + min (uAp u) 4} else u) (tUnits t)}

nextSide :: Battle ()
nextSide = do
  modify' $ \t -> t {tCur = Just (UnitId 0), tTries = 0}
  turn <- gets tTurn
  if turn == Militia
    then modify' (\t -> t {tTurn = Regime}) >> refresh Regime
    else do
      modify' $ \t -> t {tTurn = Mercs, tRound = tRound t + 1}
      refresh Mercs
      modify' $ \t -> t {tBanner = 50}
      void look
      noticed <- spot
      t <- get
      let live = noticed || any (\u -> uAlive u && uTeam u == Regime && uSeen u) (tUnits t)
          quiet = if live then 0 else tQuiet t + 1
      put t {tQuiet = quiet}
      when (quiet >= 3 && not (tDefend t)) $ do
        modify' $ \s -> s {tCombat = False, tKnown = Nothing, tUnits = mapS (\u -> if uTeam u == Regime then u {uAlert = False} else u) (tUnits s)}
        tell "The trail is cold. Your team moves freely again."
      forM_ (tSel t) $ \sel -> do
        u <- getUnit sel
        when (uAlive u) $ focus (uX u) (uY u)
      replan

-- | The best visible target for a unit.
target :: Tac -> UnitId -> Maybe UnitId
target t a = snd (foldl' pick (-1, Nothing) (indexed t))
  where
    u = unit t a
    pick (top, best) (n, v)
      | uAlive v && hostile (uTeam u) (uTeam v) && sees t u v && q > top = (q, Just n)
      | otherwise = (top, best)
      where
        q = chance t u v snapShot * 2 + (100 - uHp v) `quot` 2 + 30 - apart u v

-- | One decision of a computer-run unit. Returns False when it is finished.
think :: UnitId -> Battle Bool
think a = do
  t <- get
  let u = unit t a
  if uAmmo u <= 0
    then reload a
    else case target t a of
      Just b -> engage a b
      Nothing
        | not (uAlert u) && uTeam u == Regime -> patrol u
        | tTries t >= 2 -> pure False
        | otherwise -> do
            modify' $ \s -> s {tTries = tTries s + 1}
            case tKnown t of
              -- militia hold their ground unless the enemy is close by
              Just (gx, gy) | uTeam u /= Militia -> do
                (x, y) <- if dist (uX u) (uY u) gx gy <= 2 then (,) <$> below' mapN <*> below' mapN else pure (gx, gy)
                send a x y (uAp u * 2 `quot` 3)
              _ -> pure False
  where
    -- sentries stretch their legs
    patrol u = do
      tries <- gets tTries
      strolls <- if tries == 0 then chance' 25 else pure False
      if not strolls
        then pure False
        else do
          modify' $ \s -> s {tTries = 9}
          x <- (\d -> iclamp (uX u + d) 0 (mapN - 1)) <$> draw' (rangeR (-2) 2)
          y <- (\d -> iclamp (uY u + d) 0 (mapN - 1)) <$> draw' (rangeR (-2) 2)
          ok <- gets (\t -> free t x y)
          if ok then send a x y 6 else pure False

-- | Tries each option in turn until one of them acts.
firstOf :: [Battle Bool] -> Battle Bool
firstOf [] = pure False
firstOf (m : ms) = m >>= \done -> if done then pure True else firstOf ms

-- | What a computer-run unit does about a target it can see.
engage :: UnitId -> UnitId -> Battle Bool
engage a b = do
  t <- get
  let u = unit t a
      e = unit t b
      w = weapon (uWpn u)
      d = apart u e
      near = sum [if hostile (uTeam o) (uTeam u) then 1 else -3 | o <- unitList t, uAlive o, apart o e <= 2] :: Int
      dugIn = cover t (uX u, uY u) (uX e, uY e) (uCrouch e) > 20
      wantsGrenade = uGren u > 0 && uAp u >= grenadeAp && d > 3 && d <= grenadeRange && (near >= 2 || dugIn) && near > 0
      c = chance t u e snapShot
      cost = shotAp u snapShot
      exposed = c < 42 || cover t (uX e, uY e) (uX u, uY u) True == 0
      attack = do
        steady <-
          if wBurst w > 0 && c > 38 && uAmmo u >= wBurst w && uAp u >= cost + 3
            then chance' 55
            else pure False
        headshot <- if c > 80 then chance' 40 else pure False
        let extra = if steady || (uAp u >= cost * 2 && c > 45) then 0 else iclamp ((uAp u - cost) `quot` 2) 0 3
        shoot a b (Aim extra (if headshot then Head else Body) steady) Chosen
      duck
        | not (uCrouch u) && uAp u >= 2 = True <$ onUnit a (\v -> v {uAp = uAp v - 2, uCrouch = True})
        | otherwise = pure False
  lob <- if wantsGrenade then chance' 60 else pure False
  if lob
    then throw a (uX e) (uY e)
    else
      firstOf
        [ -- look for a better firing position first
          if tTries t < 1 && uAp u >= cost + 4 && exposed
            then modify' (\s -> s {tTries = tTries s + 1}) >> position a e (uAp u - cost)
            else pure False
        , do
            -- out of effective range: close the distance instead of staring
            tries <- gets tTries
            if c < 22 && tries < 2
              then modify' (\s -> s {tTries = 2}) >> send a (uX e) (uY e) (uAp u * 2 `quot` 3)
              else pure False
        , if uAp u >= cost && c >= 8 then attack else duck
        ]

-- | Walks toward a point, spending at most the budget.
send :: UnitId -> Int -> Int -> Int -> Battle Bool
send a x y budget = do
  u <- getUnit a
  explore (under u) ThroughPeople (uCrouch u)
  t <- get
  let affordable = takeWhile (any (<= budget) . costTo (tReach t)) (route (tReach t) (cell x y))
      standable c = uncurry (unitAt t) (cellXY c) == Nothing
      path = reverse (dropWhile (not . standable) (reverse affordable))
  if null path
    then pure False
    else do
      when (uCrouch u && budget > 8) $ onUnit a $ \v -> v {uCrouch = False}
      modify' $ \s -> s {tPath = path, tMover = Just a}
      pure True

-- | Moves to a nearby tile with better odds against an enemy, if there is one.
position :: UnitId -> Unit -> Int -> Battle Bool
position a e budget = do
  u <- getUnit a
  exploreFrom a
  t <- get
  let score p cost
        | c == 0 || not (sees t p e) = -50
        | otherwise = c + cover t (uX e, uY e) (uX p, uY p) True - cost
        where
          c = chance t p e snapShot
      options =
        [ (score u {uX = x, uY = y} c, (x, y))
        | y <- [max 0 (uY u - 6) .. min mapN (uY u + 7) - 1]
        , x <- [max 0 (uX u - 6) .. min mapN (uX u + 7) - 1]
        , Just c <- [costTo (tReach t) (cell x y)]
        , c > 0 && c <= budget && unitAt t x y == Nothing
        ]
      better (top, best) (q, p) = if q > top then (q, Just p) else (top, best)
  case snd (foldl' better (score u 0 + 10, Nothing) options) of
    Nothing -> pure False
    Just (x, y) -> True <$ put t {tPath = route (tReach t) (cell x y), tMover = Just a}

-- | One 60 Hz tick: animation first, then whoever is acting.
stepTac :: Battle ()
stepTac = do
  modify' $ \t ->
    t { tUnits = mapS (\u -> if uMv u > 0 || uHurt u > 0 then u {uMv = dec (uMv u), uHurt = dec (uHurt u)} else u) (tUnits t)
      , tTracers = Seq.filter ((< 14) . tcT) (mapS (\k -> k {tcT = tcT k + 1}) (tTracers t))
      , tBlasts = Seq.filter ((< 34) . bT) (mapS (\b -> b {bT = bT b + 1}) (tBlasts t))
      , tFloats = Seq.filter ((< 60) . fltT) (mapS (\f -> f {fltT = fltT f + 1}) (tFloats t))
      , tMsgT = dec (tMsgT t)
      , tBanner = dec (tBanner t)
      , tCamX = tCamX t + (tToX t - tCamX t) * 0.14
      , tCamY = tCamY t + (tToY t - tCamY t) * 0.14
      }
  lobs 0
  t <- get
  let act
        | tDone t /= Fighting = put t {tDoneT = tDoneT t + 1}
        | tWait t > 0 = put t {tWait = tWait t - 1}
        | not (Seq.null (tLobs t)) = pure ()
        | foesLeft t == 0 = put t {tDone = Victory} >> snd' SfxPower
        | mercsLeft t == 0 = put t {tDone = Defeat}
        | Just m <- tMover t = case tPath t of
            [] -> put t {tMover = Nothing}
            c : rest -> advance m c rest
        | tTurn t == Mercs = unless (any (uAlive . unit t) (tSel t)) replan
        | otherwise = computer
  act
  where
    dec n = if n > 0 then n - 1 else n
    lobs n = do
      t <- get
      when (n < Seq.length (tLobs t)) $ do
        let l = (\q -> q {lT = lT q - 1}) (Seq.index (tLobs t) n)
        if lT l <= 0
          then put t {tLobs = swapRemove n (tLobs t)} >> explode l >> lobs n
          else put t {tLobs = Seq.update n l (tLobs t)} >> lobs (n + 1)

-- | Computer sides act one unit at a time.
computer :: Battle ()
computer = do
  t <- get
  case tCur t of
    Nothing -> nextSide
    Just k -> do
      let u = unit t k
      busy <- if uTeam u == tTurn t && uAlive u then think k else pure False
      if busy
        then do
          v <- getUnit k
          when (uSeen v || uTeam v == Militia) $ focus (uX v) (uY v)
        else do
          modify' $ \s -> s {tCur = find (> k) (unitIds t), tTries = 0}
          computer

-- | One automatic decision for the player's side, used by playtests.
botAct :: Battle ()
botAct = do
  everybody <- gets unitIds
  acted <- firstOf (map consider everybody)
  unless acted $ do
    modify' $ \t -> t {tCur = Nothing}
    fighting <- gets tCombat
    -- nothing sensible to do: make noise and let them come
    if fighting then endTurn else beginCombat
  where
    consider n = do
      t0 <- get
      let u = unit t0 n
      if not (uAlive u && uTeam u == Mercs && (not (tCombat t0) || uAp u >= 6))
        then pure False
        else do
          put t0 {tSel = Just n}
          replan
          loaded <- if uAmmo u <= 0 then reload n else pure False
          t <- get
          let shootable = [v | Just v <- [target t n], chance t u (unit t v) snapShot {aimExtra = 2} >= 14]
          acted <-
            if loaded
              then pure True
              else case shootable of
                _ : _ -> do
                  -- the player's side gets the same brain the regime uses
                  when (tCur t /= Just n) $ put t {tCur = Just n, tTries = 0}
                  think n
                []
                  | tDefend t && tRound t < 12 -> if uCrouch u then pure False else True <$ stance n
                  | uCrouch u && uAp u >= 4 -> True <$ stance n
                  | otherwise -> approach t u
          unless acted $ onUnit n $ \v -> v {uAp = min (uAp v) 5}
          pure acted
    -- close in on the nearest living foe
    approach t u =
      let spots =
            [ (c, (x, y))
            | e <- unitList t
            , uAlive e && uTeam e == Regime
            , y <- [max 0 (uY e - 5) .. min mapN (uY e + 6) - 1]
            , x <- [max 0 (uX e - 5) .. min mapN (uX e + 6) - 1]
            , dist x y (uX e) (uY e) <= wRange (weapon (uWpn u)) * 2 `quot` 3
            , Just c <- [costTo (tReach t) (cell x y)]
            , c > 0
            , los t x y (uX e) (uY e) /= Nothing
            ]
          nearest (top, best) (c, p) = if c < top then (c, Just p) else (top, best)
       in case snd (foldl' nearest (9999, Nothing) spots) of
            Nothing -> pure False
            Just (x, y) -> firstOf [uncurry go (cellXY c) | c <- reverse (route (tReach t) (cell x y)), not (tCombat t) || any (<= uAp u - 4) (costTo (tReach t) c)]
