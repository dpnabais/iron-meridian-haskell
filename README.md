# Iron Meridian, the Haskell version

The same game as `../iron-meridian`, rewritten completely in Haskell. A campaign in the spirit of two
90s classics: the vertical shoot 'em up *Tyrian* and the strategy and turn-based tactics of *Jagged
Alliance 2*. All code, art, music and names are original.

You land on the island of Meridia with a gunship and some cash. Hire soldiers, take sectors, earn
income, train militia, survive counter-attacks and air raids, and capture the Citadel in the east.

## Starting the game

- **macOS 13 or later (Apple silicon and Intel):** unzip and open `Iron Meridian.app`. The app is not
  notarized by Apple, so the first time you may need System Settings > Privacy & Security > Open Anyway.
- **Windows 10 or 11 (64-bit):** unzip and run `IronMeridian.exe`. SmartScreen may ask first, because
  the program is not signed.
- **Linux (x86_64 or arm64, glibc 2.29+):** unpack and run `./iron-meridian`. It uses X11 (or XWayland)
  and ALSA, which desktop distributions normally include.

F11 toggles full screen and M toggles music everywhere. The campaign saves itself after each battle.
This version keeps its own save file, so it does not touch one from the original.

## How a turn of the war goes

1. **Strategy map.** Click the sector with your squad, then a flashing neighbour, then *Attack*.
2. **Air assault (optional).** Fly the gunship through the defences and beat the boss. Winning removes a
   third of the garrison and pays salvage. Losing wounds the squad. You can also attack on foot.
3. **Ground battle.** Turn based, with action points, cover, line of sight, aimed shots, burst fire,
   grenades, first aid, interrupts and destructible scenery.
4. **Between battles.** Upgrade the gunship in the hangar, equip soldiers in the armory, rest, train militia.

| In the air | |
|---|---|
| Arrows / WASD, or hold the mouse button | fly (the mouse also fires) |
| Space | fire |
| B, Ctrl or right click | bomb |
| Shift | fly slowly |
| P or Esc | pause |

| On the ground | |
|---|---|
| Click ground / enemy / soldier | move / shoot / select |
| Mouse wheel or 1-4 | aim longer for more AP |
| Z, F, C, R | body part, burst, crouch, reload |
| G, H | grenade, first aid |
| Tab or Space | next soldier |
| E or Enter | end turn |
| Arrows or screen edges | look around |

## The code

Everything is Haskell and only needs the libraries that come with GHC. There are no C files: the window,
input and sound code calls each system's own libraries through Haskell's foreign function interface.

| Module | |
|---|---|
| `Iron.Game`, `Iron.Data`, `Iron.Save` | the campaign, its fixed facts, and save files |
| `Iron.Air` | the shooter |
| `Iron.Tac`, `Iron.TacView` | ground battle rules and AI; drawing and orders |
| `Iron.Screens`, `Iron.Run` | menus and the main loop |
| `Iron.Canvas`, `Iron.Model`, `Iron.Art`, `Iron.Font` | the software renderer and the sprite modeller |
| `Iron.Audio` | the synthesiser and songs |
| `Iron.Plat.Mac`, `.Windows`, `.Linux`, `.Headless` | one layer per system, and a windowless one for tests |

The rules are pure functions and `State` actions, so the same seed and input always give the same game.
Given both, this version draws exactly the same frames as the original.

## Building

With GHC 9.12.5 (9.10 or later should also work): `cabal run iron-meridian`, or `cabal test`.

`./build.sh` makes the release packages and lists its steps when run alone. GHC cannot build for another
system, so the Linux program is compiled on Linux, and the Windows one on Windows or under Wine.

Playtests run without a window when `IRON_HEADLESS=1`; see `src/Iron/Plat/Headless.hs` for the settings.
