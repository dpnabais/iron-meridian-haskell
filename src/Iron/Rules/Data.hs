-- | Fixed facts: the island, weapons, soldiers for hire and shop prices.
module Iron.Rules.Data
  ( sectors, sectorKind, kindAt, sectorXY, sectorAt, sectorName, sectorIncome, kindName, gridName, neighbours, home, capital
  , WeaponDef (..), weapon
  , MercDef (..), mercDef, mercIds, nick, pay
  , GunDef (..), gun, PodDef (..), podDef
  ) where

import Data.Array
import Iron.Rules.Types

-- | A constant table, indexed from zero.
table :: [a] -> Array Int a
table xs = listArray (0, length xs - 1) xs

-- The island --------------------------------------------------------------------

-- | Every square of the map, row by row, sea included.
sectors :: [SectorId]
sectors = map SectorId [0 .. 47]

-- | Column 0 to 7 from the west, and row 0 to 5 from the north.
sectorXY :: SectorId -> (Int, Int)
sectorXY (SectorId s) = let (y, x) = s `quotRem` 8 in (x, y)

sectorAt :: Int -> Int -> SectorId
sectorAt x y = SectorId (y * 8 + x)

sectorKind :: SectorId -> SectorKind
sectorKind (SectorId s) = sectorMap ! s

kindAt :: Int -> Int -> SectorKind
kindAt x y = sectorKind (sectorAt x y)

sectorMap :: Array Int SectorKind
sectorMap =
  table . map letterKind $
    concat
      [ "~~jtdsm~"
      , "~jmjfddt"
      , "Hfjsatdj"
      , "~tjfamfC"
      , "~~fjsjt~"
      , "~~~mjf~~"
      ]
  where
    letterKind ch = case ch of
      'H' -> Beachhead
      'f' -> Farmland
      'j' -> Jungle
      'd' -> Desert
      't' -> Town
      'm' -> Mine
      'a' -> Airfield
      's' -> MissileSite
      'C' -> Capital
      _ -> Sea

-- | Where the campaign starts, and where it is won.
home, capital :: SectorId
home = sectorAt 0 2
capital = sectorAt 7 3

-- | The land sectors beside one: west, east, north, south.
neighbours :: SectorId -> [SectorId]
neighbours s =
  [ sectorAt i j
  | (i, j) <- [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]
  , i >= 0 && i < 8 && j >= 0 && j < 6
  , kindAt i j /= Sea
  ]
  where
    (x, y) = sectorXY s

sectorName :: SectorId -> String
sectorName (SectorId s) = sectorNames ! s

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

sectorIncome :: SectorId -> Int
sectorIncome s = case sectorKind s of
  Mine -> 2000
  Town -> 1100
  Airfield -> 600
  Farmland -> 400
  Capital -> 2500
  Jungle -> 150
  Desert -> 150
  MissileSite -> 0
  Beachhead -> 0
  Sea -> 0

kindName :: SectorKind -> String
kindName k = case k of
  Beachhead -> "Beachhead base"
  Farmland -> "Farmland"
  Jungle -> "Jungle"
  Desert -> "Desert"
  Town -> "Town"
  Mine -> "Mine"
  Airfield -> "Airfield"
  MissileSite -> "Missile site"
  Capital -> "Capital"
  Sea -> "Open sea"

-- | A grid label such as @B4@.
gridName :: SectorId -> String
gridName s = let (x, y) = sectorXY s in ("ABCDEF" !! y) : show (x + 1)

-- Weapons -----------------------------------------------------------------------

data WeaponDef = WeaponDef
  { wName :: String
  , wDmg, wRange, wAp, wMag :: Int
  , wBurst :: Int -- ^ rounds in an automatic burst; 0 when it has none
  , wPrice :: Int
  , wAcc :: Int -- ^ flat accuracy adjustment
  }

weapon :: Weapon -> WeaponDef
weapon k = case k of
  --               name          dmg rng ap mag burst price accuracy
  Marlin ->   WeaponDef "Marlin 9mm"   20  9  6 12 0  300 0
  Ruger ->    WeaponDef "Ruger .44"    32 10  8  6 0  700 2
  Kestrel ->  WeaponDef "Kestrel SMG"  19 11  7 30 4 1200 (-2)
  Breacher -> WeaponDef "Breacher 12G" 48  7  9  7 0 1500 14
  AK7 ->      WeaponDef "AK-7 Rifle"   30 17  9 30 3 2800 4
  Volker ->   WeaponDef "Volker G4"    34 18 10 20 3 4200 8
  Hammer ->   WeaponDef "Hammer LMG"   33 16 11 60 6 5200 (-4)
  Longbow ->  WeaponDef "Longbow .338" 58 26 13  5 0 6500 16

-- The gunship -------------------------------------------------------------------

-- | A front gun: name, note, price, power drawn per shot, frames between shots.
data GunDef = GunDef {gName, gNote :: String, gPrice, gDrain, gRate :: Int}

gun :: Gun -> GunDef
gun k = case k of
  PulseCannon -> GunDef "Pulse Cannon" "Reliable stream" 0 6 7
  ScatterVulcan -> GunDef "Scatter Vulcan" "Wide fan" 2500 9 9
  LanceBeam -> GunDef "Lance Beam" "Piercing, fast" 5000 8 5
  RocketRack -> GunDef "Rocket Rack" "Heavy, slow" 6000 16 20
  WaveEmitter -> GunDef "Wave Emitter" "Growing arc" 8000 14 12

data PodDef = PodDef {podName, podNote :: String, podPrice :: Int}

podDef :: Pod -> PodDef
podDef k = case k of
  NoPods -> PodDef "No sidekicks" "" 0
  TwinMiniguns -> PodDef "Twin Miniguns" "Extra bullets" 2000
  HomingDarts -> PodDef "Homing Darts" "Seek targets" 4500
  PlasmaOrbs -> PodDef "Plasma Orbs" "Slow, strong" 6500

-- Soldiers for hire -------------------------------------------------------------

data MercDef = MercDef
  { dName, dNick, dBio :: String
  , dHp, dAgi, dMrk, dMed, dLvl, dPay :: Int
  , dWpn :: Weapon
  }

mercDef :: MercId -> MercDef
mercDef (MercId i) = mercDefs ! i

nick :: MercId -> String
nick = dNick . mercDef

pay :: MercId -> Int
pay = dPay . mercDef

mercIds :: [MercId]
mercIds = map MercId (indices mercDefs)

mercDefs :: Array Int MercDef
mercDefs =
  table
    [ MercDef "Tomas Reyes" "Dusty" "Ex-border patrol. Steady under fire and never complains about the food." 72 74 68 22 2 140 Kestrel
    , MercDef "Ingrid Falk" "Frost" "Mountain infantry. Moves quickly, shoots straight, says very little." 66 82 74 30 3 210 Kestrel
    , MercDef "Dr. Amara Osei" "Doc" "Field surgeon who would rather patch holes than make them. Can do both." 60 70 56 88 2 170 Marlin
    , MercDef "Boris Dragunsky" "Bear" "Kicks doors down for a living. Knocking costs extra." 88 58 62 10 2 180 Breacher
    , MercDef "Yuki Tanabe" "Needle" "Competition shooter. Considers a chest hit to be a rounding error." 70 68 90 18 4 380 AK7
    , MercDef "Pip Calloway" "Pip" "First contract. Fast on two feet and extremely eager to be useful." 58 90 60 25 1 90 Ruger
    , MercDef "Marcus Steele" "Steele" "Career sergeant. Has been shot at on six continents and kept a list." 80 72 80 35 5 520 Volker
    , MercDef "Sable Lindqvist" "Sable" "Long-range specialist. Bring this one when the target is far away." 64 66 96 20 5 680 Longbow
    , MercDef "Otto Brandt" "Anvil" "Carries a machine gun the way other people carry an umbrella." 92 54 70 12 4 480 Hammer
    , MercDef "Gus Pettifer" "Gramps" "Forty years in, two good knees between three operations. Bargain rate." 55 62 48 40 1 60 Marlin
    , MercDef "Leila Haddad" "Mercy" "Combat medic with a rifle and a very low tolerance for dying." 74 78 78 94 5 590 AK7
    , MercDef "The Heron" "Heron" "Nobody has seen the file. The file has been seen reading itself." 78 88 86 28 6 850 Volker
    ]
