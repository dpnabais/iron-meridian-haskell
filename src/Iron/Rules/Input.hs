-- | One frame of the player's input, as the rules see it.
module Iron.Rules.Input
  ( Input (..), inputFromKeys, down, hit, letter, inside
  , kUp, kDown, kLeft, kRight, kSpace, kEnter, kEsc, kTab, kShift, kCtrl, k0, kF11
  ) where

import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed
import Data.Bits
import Data.Char (ord)

-- | One frame of input. A key has bit 0 while held and bit 1 on the frame it went down.
data Input = Input
  { iKeys :: !(UArray Int Int)
  , iMx, iMy :: !Int
  , iClick, iRclick, iHeld :: !Bool
  , iWheel :: !Int
  }

-- | Slots 0..55 are keys, 56 and 57 mouse buttons, 60..62 pointer position and wheel.
inputFromKeys :: UArray Int Int -> Input
inputFromKeys k =
  Input k (k ! 60) (k ! 61) (testBit (k ! 56) 1) (testBit (k ! 57) 1) (testBit (k ! 56) 0) (k ! 62)

down, hit :: Input -> Int -> Bool
down i k = testBit (unsafeAt (iKeys i) k) 0
hit i k = testBit (unsafeAt (iKeys i) k) 1

kUp, kDown, kLeft, kRight, kSpace, kEnter, kEsc, kTab, kShift, kCtrl, k0, kF11 :: Int
kUp = 0
kDown = 1
kLeft = 2
kRight = 3
kSpace = 4
kEnter = 5
kEsc = 6
kTab = 7
kShift = 8
kCtrl = 9
k0 = 10
kF11 = 47

-- | The key code of a letter key.
letter :: Char -> Int
letter ch = 20 + ord ch - ord 'A'

inside :: Input -> Int -> Int -> Int -> Int -> Bool
inside i x y w h = iMx i >= x && iMx i < x + w && iMy i >= y && iMy i < y + h
