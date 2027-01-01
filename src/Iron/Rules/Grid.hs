-- | The square battlefield as a data structure: tiles, what is on them, and the shortest way across.
--
-- 'Cell' and 'Grid' keep their insides to themselves. Code elsewhere can only make a cell from a
-- position and look things up with it, and every lookup is bounds-checked.
module Iron.Rules.Grid
  ( mapN, onMap, tiles
  , Cell, cell, cellXY
  , Grid, filled, gridAt, setAt, marked
  , Reach, noReach, flood, costTo, route
  ) where

import Control.Monad.ST
import Data.Array.ST
import Data.Array.Unboxed
import Iron.Rules.Types

-- | The side of the map, in tiles.
mapN :: Int
mapN = 26

onMap :: Int -> Int -> Bool
onMap x y = x >= 0 && y >= 0 && x < mapN && y < mapN

-- | Every position, row by row.
tiles :: [(Int, Int)]
tiles = [(x, y) | y <- [0 .. mapN - 1], x <- [0 .. mapN - 1]]

-- | One tile of the map.
newtype Cell = Cell Int deriving (Eq)

-- | The tile at x and y, which must be on the map.
cell :: Int -> Int -> Cell
cell x y = Cell (y * mapN + x)
{-# INLINE cell #-}

cellXY :: Cell -> (Int, Int)
cellXY (Cell c) = let (y, x) = c `quotRem` mapN in (x, y)

lastCell :: Int
lastCell = mapN * mapN - 1

-- | One value for every tile, stored compactly.
newtype Grid a = Grid (UArray Int Int)

filled :: Enum a => a -> Grid a
filled v = Grid (listArray (0, lastCell) (repeat (fromEnum v)))

gridAt :: Enum a => Grid a -> Cell -> a
gridAt (Grid a) (Cell c) = toEnum (a ! c)
{-# INLINE gridAt #-}

setAt :: Enum a => Cell -> a -> Grid a -> Grid a
setAt (Cell c) v (Grid a) = Grid (a // [(c, fromEnum v)])

-- | A grid that is true on the tiles given.
marked :: [Cell] -> Grid Bool
marked cs = Grid (accumArray (\_ v -> v) 0 (0, lastCell) [(c, 1) | Cell c <- cs])

-- | What it costs to walk from one tile to every other, and the way there.
data Reach = Reach {rCost, rFrom :: UArray Int Int}

-- | Stands for "no way there" and "nowhere before this".
unreachable, start :: Int
unreachable = 9999
start = -1

-- | Nothing can be reached yet.
noReach :: Reach
noReach = Reach (listArray (0, lastCell) (repeat unreachable)) (listArray (0, lastCell) (repeat start))

-- | Spreads outward from a tile. The questions are whether a tile is solid (nobody squeezes past the
-- corner of one), whether somebody may stand there, and what a step onto it costs, diagonal or not.
flood :: (Cell -> Bool) -> (Cell -> Bool) -> (Bool -> Cell -> Int) -> Cell -> Reach
flood solid open cost (Cell c0) = uncurry Reach $ runST $ do
  reach <- newArray (0, lastCell) unreachable :: ST s (STUArray s Int Int)
  from <- newArray (0, lastCell) start :: ST s (STUArray s Int Int)
  let visit c = do
        d <- readArray reach c
        let (x, y) = cellXY (Cell c)
            try' k = do
              let (dx, dy) = step k
                  !nx = x + dx
                  !ny = y + dy
                  diagonal = dx /= 0 && dy /= 0
                  !to@(Cell n) = cell nx ny
              if onMap nx ny && open to && not (diagonal && (solid (cell x ny) || solid (cell nx y)))
                then do
                  let !w = d + cost diagonal to
                  old <- readArray reach n
                  if w < old then [n] <$ (writeArray reach n w >> writeArray from n c) else pure []
                else pure []
        concat <$> mapM try' every
      -- a queue as a front list and a reversed back list
      run [] [] = pure ()
      run [] back = run (reverse back) []
      run (c : front) back = visit c >>= run front . foldl' (flip (:)) back
  writeArray reach c0 0
  run [c0] []
  (,) <$> freeze' reach <*> freeze' from
  where
    freeze' :: STUArray s Int Int -> ST s (UArray Int Int)
    freeze' = freeze
{-# INLINE flood #-}

-- | The cost of walking to a tile, if there is a way.
costTo :: Reach -> Cell -> Maybe Int
costTo r (Cell c) = let d = rCost r ! c in if d >= unreachable then Nothing else Just d
{-# INLINE costTo #-}

-- | The way to a tile, first step first; empty when there is none.
route :: Reach -> Cell -> [Cell]
route r to@(Cell c0)
  | costTo r to == Nothing = []
  | otherwise = back c0 []
  where
    back c acc = let p = rFrom r ! c in if p == start then acc else back p (Cell c : acc)
