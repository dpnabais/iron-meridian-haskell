-- | One frame of the player's input, as the rules see it.
module Iron.Rules.Input
  ( Input, iMx, iMy, iClick, iRclick, iHeld, iWheel, Press (..), inputFrom, down, hit, inside
  , Key, keyFromCode, keyCount, keyIndex, letter, digit
  , kUp, kDown, kLeft, kRight, kSpace, kEnter, kEsc, kTab, kShift, kCtrl, kF11, kMouse, kMouseRight
  ) where

import Data.Array
import Data.Char (ord)

-- | A key or mouse button. Only the names below can be used to make one.
newtype Key = Key Int deriving (Eq)

keyCount :: Int
keyCount = 60

-- | The number a key has in playtest scripts, for turning one into a 'Key'.
keyFromCode :: Int -> Maybe Key
keyFromCode k = if k >= 0 && k < keyCount then Just (Key k) else Nothing

keyIndex :: Key -> Int
keyIndex (Key k) = k

kUp, kDown, kLeft, kRight, kSpace, kEnter, kEsc, kTab, kShift, kCtrl, kF11, kMouse, kMouseRight :: Key
kUp = Key 0
kDown = Key 1
kLeft = Key 2
kRight = Key 3
kSpace = Key 4
kEnter = Key 5
kEsc = Key 6
kTab = Key 7
kShift = Key 8
kCtrl = Key 9
kF11 = Key 47
kMouse = Key 56
kMouseRight = Key 57

-- | The keys 0 to 9.
digit :: Int -> Key
digit n = Key (10 + n)

-- | A letter key, named by its capital.
letter :: Char -> Key
letter ch = Key (20 + ord ch - ord 'A')

-- | What a key is doing: 'Pressed' only on the frame it goes down, then 'Held'. A quick tap can go
-- down and come up again within one frame, which is 'Tapped'.
data Press = Up | Held | Tapped | Pressed deriving (Eq, Enum, Bounded, Show)

data Input = Input
  { iKeys :: !(Array Int Press)
  , iMx, iMy :: !Int
  , iClick, iRclick, iHeld :: !Bool
  , iWheel :: !Int
  }

-- | Builds a frame of input from the state of every key, the pointer and the wheel.
inputFrom :: (Key -> Press) -> (Int, Int) -> Int -> Input
inputFrom f (x, y) wheel = i {iClick = hit i kMouse, iRclick = hit i kMouseRight, iHeld = down i kMouse}
  where
    i = Input (listArray (0, keyCount - 1) [f (Key k) | k <- [0 .. keyCount - 1]]) x y False False False wheel

down, hit :: Input -> Key -> Bool
down i (Key k) = iKeys i ! k `elem` [Held, Pressed]
hit i (Key k) = iKeys i ! k `elem` [Tapped, Pressed]

-- | Whether the pointer is in a box.
inside :: Input -> Int -> Int -> Int -> Int -> Bool
inside i x y w h = iMx i >= x && iMx i < x + w && iMy i >= y && iMy i < y + h
