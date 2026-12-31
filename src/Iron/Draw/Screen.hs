{-# LANGUAGE DerivingStrategies #-}

-- | What a menu is allowed to do, stated as a type.
--
-- A 'Screen' can draw ('draw'), change the campaign ('campaign' and the state functions), and leave
-- early ('done'). There is no way to run 'IO' in it: no files, no sound device, no system calls.
-- Menus ask for sounds, saving and quitting by leaving a note in the 'Game', and the main loop
-- decides what to do about it.
module Iron.Draw.Screen (Screen, runScreen, draw, campaign, done) where

import Control.Monad.Except
import Control.Monad.State.Strict
import Iron.Draw.Canvas
import Iron.Rules.Game

newtype Screen a = Screen (ExceptT () (StateT Game Paint) a)
  deriving newtype (Functor, Applicative, Monad, MonadState Game)

-- | Draws a screen and gives back the campaign as the player left it.
runScreen :: Screen () -> Game -> Paint Game
runScreen (Screen s) = execStateT (runExceptT s)

draw :: Paint a -> Screen a
draw = Screen . lift . lift

-- | Runs campaign rules from a menu.
campaign :: Campaign a -> Screen a
campaign m = state (runState m)

-- | Leaves the screen at once, after a click has changed what is showing.
done :: Screen a
done = Screen (throwError ())
