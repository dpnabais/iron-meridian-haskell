-- | Fixed facts: the island, weapons, soldiers for hire and shop prices.
module Iron.Rules.Data where

import Data.Array
import Data.Array.Unboxed (UArray)
import qualified Data.Array.Unboxed as U

-- | A constant table, indexed from zero.
table :: [a] -> Array Int a
table xs = listArray (0, length xs - 1) xs

utable :: [Int] -> UArray Int Int
utable xs = U.listArray (0, length xs - 1) xs

-- | Every sector, row by row.
sectors :: [Int]
sectors = [0 .. 47]

-- | ~ sea, H home, f farmland, j jungle, d desert, t town, m mine, a airfield, s missile site, C capital
sectorKind :: Int -> Char
sectorKind s = sectorMap ! s

sectorMap :: Array Int Char
sectorMap = table "~~jtdsm~~jmjfddtHfjsatdj~tjfamfC~~fjsjt~~~~mjf~~"

data WeaponDef = WeaponDef
  { wName :: String
  , wDmg, wRange, wAp, wMag :: !Int
  , wBurst :: !Int -- ^ rounds in an automatic burst; 0 when it has none
  , wPrice :: !Int
  , wAcc :: !Int -- ^ flat accuracy adjustment
  }

weapon :: Int -> WeaponDef
weapon k = weapons ! k

weaponCount :: Int
weaponCount = 8

weapons :: Array Int WeaponDef
weapons =
  table
    [ WeaponDef "Marlin 9mm" 20 9 6 12 0 300 0
    , WeaponDef "Ruger .44" 32 10 8 6 0 700 2
    , WeaponDef "Kestrel SMG" 19 11 7 30 4 1200 (-2)
    , WeaponDef "Breacher 12G" 48 7 9 7 0 1500 14
    , WeaponDef "AK-7 Rifle" 30 17 9 30 3 2800 4
    , WeaponDef "Volker G4" 34 18 10 20 3 4200 8
    , WeaponDef "Hammer LMG" 33 16 11 60 6 5200 (-4)
    , WeaponDef "Longbow .338" 58 26 13 5 0 6500 16
    ]

data MercDef = MercDef
  { dName, dNick, dBio :: String
  , dHp, dAgi, dMrk, dMed, dLvl, dPay, dWpn :: !Int
  }

mercDef :: Int -> MercDef
mercDef i = mercDefs ! i

nick :: Int -> String
nick = dNick . mercDef

pay :: Int -> Int
pay = dPay . mercDef

mercCount :: Int
mercCount = 12

mercIds :: [Int]
mercIds = [0 .. mercCount - 1]

mercDefs :: Array Int MercDef
mercDefs =
  table
    [ MercDef "Tomas Reyes" "Dusty" "Ex-border patrol. Steady under fire and never complains about the food." 72 74 68 22 2 140 2
    , MercDef "Ingrid Falk" "Frost" "Mountain infantry. Moves quickly, shoots straight, says very little." 66 82 74 30 3 210 2
    , MercDef "Dr. Amara Osei" "Doc" "Field surgeon who would rather patch holes than make them. Can do both." 60 70 56 88 2 170 0
    , MercDef "Boris Dragunsky" "Bear" "Kicks doors down for a living. Knocking costs extra." 88 58 62 10 2 180 3
    , MercDef "Yuki Tanabe" "Needle" "Competition shooter. Considers a chest hit to be a rounding error." 70 68 90 18 4 380 4
    , MercDef "Pip Calloway" "Pip" "First contract. Fast on two feet and extremely eager to be useful." 58 90 60 25 1 90 1
    , MercDef "Marcus Steele" "Steele" "Career sergeant. Has been shot at on six continents and kept a list." 80 72 80 35 5 520 5
    , MercDef "Sable Lindqvist" "Sable" "Long-range specialist. Bring this one when the target is far away." 64 66 96 20 5 680 7
    , MercDef "Otto Brandt" "Anvil" "Carries a machine gun the way other people carry an umbrella." 92 54 70 12 4 480 6
    , MercDef "Gus Pettifer" "Gramps" "Forty years in, two good knees between three operations. Bargain rate." 55 62 48 40 1 60 0
    , MercDef "Leila Haddad" "Mercy" "Combat medic with a rifle and a very low tolerance for dying." 74 78 78 94 5 590 4
    , MercDef "The Heron" "Heron" "Nobody has seen the file. The file has been seen reading itself." 78 88 86 28 6 850 5
    ]

sectorName :: Int -> String
sectorName s = sectorNames ! s

sectorNames :: Array Int String
sectorNames =
  table
    [ "", "", "Fern Hollow", "Port Alma", "Dry Basin", "Redstone SAM", "Copper Ridge", ""
    , "", "Mistwood", "Alma Mine", "Vine Pass", "Long Acre", "The Kiln", "Salt Flats", "Eastmarch"
    , "Beachhead", "Tern Fields", "Old Growth", "Hilltop SAM", "Central Airstrip", "Meridia Town", "Glass Desert", "Thornwall"
    , "", "San Oriel", "Low Canopy", "Orchard Road", "South Airstrip", "Silver Pit", "Palace Farms", "The Citadel"
    , "", "", "Bayou Edge", "Rootmaze", "Mangrove SAM", "Black Fen", "Puerto Sol", ""
    , "", "", "", "Tin Shaft", "Heron Marsh", "Cape Verity", "", ""
    ]

sectorIncome :: Int -> Int
sectorIncome s = case sectorKind s of
  'm' -> 2000
  't' -> 1100
  'a' -> 600
  'f' -> 400
  'C' -> 2500
  'j' -> 150
  'd' -> 150
  _ -> 0

kindName :: Char -> String
kindName k = case k of
  'H' -> "Beachhead base"
  'f' -> "Farmland"
  'j' -> "Jungle"
  'd' -> "Desert"
  't' -> "Town"
  'm' -> "Mine"
  'a' -> "Airfield"
  's' -> "Missile site"
  'C' -> "Capital"
  _ -> "Open sea"

-- | A grid label such as @B4@.
gridName :: Int -> String
gridName s = ("ABCDEF" !! (s `quot` 8)) : show (s `rem` 8 + 1)

-- | A front gun: name, note, price, power drawn per shot, frames between shots.
data GunDef = GunDef {gName, gNote :: String, gPrice, gDrain, gRate :: !Int}

gun :: Int -> GunDef
gun k = gunDefs ! k

gunDefs :: Array Int GunDef
gunDefs =
  table
    [ GunDef "Pulse Cannon" "Reliable stream" 0 6 7
    , GunDef "Scatter Vulcan" "Wide fan" 2500 9 9
    , GunDef "Lance Beam" "Piercing, fast" 5000 8 5
    , GunDef "Rocket Rack" "Heavy, slow" 6000 16 20
    , GunDef "Wave Emitter" "Growing arc" 8000 14 12
    ]

-- | A sidekick: name, note, price.
podDef :: Int -> (String, String, Int)
podDef k = pods ! k
  where
    pods =
      table
        [ ("No sidekicks", "", 0)
        , ("Twin Miniguns", "Extra bullets", 2000)
        , ("Homing Darts", "Seek targets", 4500)
        , ("Plasma Orbs", "Slow, strong", 6500)
        ]

podName :: Int -> String
podName k = let (n, _, _) = podDef k in n

-- | Sound effects, shared by every part of the game.
data Sfx
  = SfxShot | SfxBoom | SfxHit | SfxClick | SfxCash | SfxAlarm | SfxLaser | SfxPower
  | SfxRifle | SfxStep | SfxHurt | SfxBigBoom | SfxReload | SfxRocket
  deriving (Eq, Show, Enum, Bounded)
