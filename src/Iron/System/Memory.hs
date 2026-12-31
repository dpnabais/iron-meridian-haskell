-- | Talking to C structures without loose offsets.
--
-- The window layers have to fill in structures that system libraries read. Each field is described
-- once, with its position and type, next to the C declaration it comes from. Writing the wrong type,
-- or a field of another structure, does not compile, and a field that would reach past the end of its
-- structure stops the program instead of overwriting something else.
module Iron.System.Memory (Struct, struct, structSize, Field, field, with0, new0, set, get) where

import Foreign

-- | A C structure called @s@: how many bytes it takes.
newtype Struct s = Struct Int

struct :: Int -> Struct s
struct = Struct

structSize :: Num n => Struct s -> n
structSize (Struct n) = fromIntegral n

-- | A field of type @a@ inside the structure @s@.
newtype Field s a = Field Int

-- | The field at a byte offset.
field :: forall a s. Storable a => Struct s -> Int -> Field s a
field (Struct n) off
  | off < 0 || off + size > n = error ("field at " ++ show off ++ " does not fit in " ++ show n ++ " bytes")
  | off `rem` alignment (undefined :: a) /= 0 = error ("field at " ++ show off ++ " is misaligned")
  | otherwise = Field off
  where
    size = sizeOf (undefined :: a)

-- | Lends a zeroed structure to an action.
with0 :: Struct s -> (Ptr s -> IO b) -> IO b
with0 (Struct n) act = allocaBytesAligned n 16 $ \p -> fillBytes p 0 n >> act p

-- | A zeroed structure that lasts as long as the program.
new0 :: Struct s -> IO (Ptr s)
new0 (Struct n) = callocBytes n

set :: Storable a => Ptr s -> Field s a -> a -> IO ()
set p (Field off) = pokeByteOff p off

get :: Storable a => Ptr s -> Field s a -> IO a
get p (Field off) = peekByteOff p off
