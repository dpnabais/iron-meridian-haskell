-- | The rules of the ground battle, gathered from the modules under "Iron.Rules.Tac".
--
-- Everything here is pure. A battle is a 'Tac' value and actions run in 'State'.
module Iron.Rules.Tac
  ( Tac (..), Unit (..), Team (..), Outcome (..), Act (..), Tracer (..), Lob (..), Blast (..), Float' (..), Battle
  , newTac, solid, unit, unitList, indexed, under, tell
  , buildTac, Deployment (..), deploy, enlist, los, dist, sees, cover, chance, shotAp, maxAp, grenadeAp, grenadeRange
  , Trigger (..), shoot, reload, throw, heal, stance, go, selectUnit, nextMerc, replan, endTurn, beginCombat
  , foesLeft, mercsLeft, stepTac, botAct, bleedOut
  ) where

import Iron.Rules.Tac.Deploy
import Iron.Rules.Tac.Orders
import Iron.Rules.Tac.Sight
import Iron.Rules.Tac.State
import Iron.Rules.Tac.Terrain
import Iron.Rules.Tac.Turns
