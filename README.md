<div align="center">

# Iron Meridian

**Fly the assault. Fight the ground war. Take back the island.**

A strategy map, turn-based tactics and a shoot 'em up in one campaign, written entirely in Haskell.

<img src="media/preview.webp" width="800" alt="Moving preview of the trailer: planning on the map, a gunship fighting a boss, and soldiers in a turn-based battle">

[Download the full trailer with sound](https://github.com/dpnabais/iron-meridian-haskell/raw/main/media/trailer.mp4) (41 seconds, 7.6 MB)

**[Download for macOS, Windows or Linux](https://github.com/dpnabais/iron-meridian-haskell/releases/latest)** ·
[How to play](#how-a-turn-of-the-war-goes) ·
[The code](#the-code) ·
[Discussions](https://github.com/dpnabais/iron-meridian-haskell/discussions)

</div>

You land on the island of Meridia with a gunship and some cash. Hire soldiers, take sectors, earn
income, train militia, survive counter-attacks and air raids, and capture the Citadel in the east.

It is a campaign in the spirit of two 90s classics: the vertical shoot 'em up *Tyrian* and the strategy
and turn-based tactics of *Jagged Alliance 2*. All code, art, music and names are original. This is the
same game as the first [Iron Meridian](https://github.com/dpnabais/iron-meridian), rewritten completely
in Haskell.

## Screenshots

| | |
|:---:|:---:|
| <img src="media/strategy-map.png" alt="Strategy map of the island with liberated sectors in green"> | <img src="media/hiring.png" alt="Hiring screen with twelve soldiers and their skills"> |
| **Plan the campaign.** Take sectors, earn income, train militia. | **Hire a team.** Twelve soldiers, each with their own skills and price. |
| <img src="media/air-assault.png" alt="The gunship dodging an assault carrier's bullets over islands"> | <img src="media/boss.png" alt="An assault carrier filling the screen with bullets over a desert"> |
| **Fly the assault.** Break through the air defences in your gunship. | **Beat the boss.** Win the air, and a third of the garrison is gone. |
| <img src="media/ground-battle.png" alt="Soldiers in a firefight between the houses of a town"> | <img src="media/grenade.png" alt="A grenade exploding among sandbags in the desert"> |
| **Fight on the ground.** Cover, line of sight, aimed shots and interrupts. | **Blow a way through.** Grenades flatten cover and scenery. |

The trailer and the screenshots are the real game, recorded in its own [playtest mode](#settings-for-playtests).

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

Everything is Haskell and only needs the libraries that come with GHC. There are no C files. It was
written by an AI, Claude, so the layout below aims to let a reader check what the code *can* do without
having to read all of it.

```mermaid
flowchart TD
  subgraph System["System: the only layer that can reach the computer"]
    Run["Run<br>main loop"] --> Plat["Plat<br>window, input, sound device, files"]
    Run --> Audio["Audio<br>synthesiser"]
  end
  subgraph Draw["Draw: can only paint"]
    Screens["Screens<br>menus"] --> AirView
    Screens --> TacView
  end
  subgraph Rules["Rules: pure functions"]
    Save --> Game
    Bot --> Game
    Game["Game<br>the campaign"] --> Air["Air<br>the flight"]
    Game --> Tac["Tac<br>the ground battle"]
  end
  Run --> Screens
  Run --> Save
  Run --> Bot
  Screens --> Game
  AirView --> Air
  TacView --> Tac
```

An arrow means "knows about". What is missing matters as much:

- **The flight and the ground battle do not know each other**, nor the campaign around them. A bug in one
  is never caused by the other.
- **Rules cannot do anything but compute.** No `IO`, no files, no screen, no sound. They leave the names of
  sounds in a list, and the main loop plays them.
- **Drawing can only draw.** `Paint` is `IO` with everything but writing pixels taken away, and every pixel
  is checked against the edges of the picture. Menus run in `Screen`, which adds changing the campaign.
- **Choices are types.** A weapon, a wall and a soldier are not numbers, so mixing them up does not compile.

The compiler enforces the last three. The test "every module keeps to its layer" enforces the arrows.

| Layer | Modules |
|---|---|
| `Iron.Base` | `Maths`, `Rng`, `Color`: arithmetic. `Maths` calls `atan2f` and `exp2f` from the C maths library. |
| `Iron.Rules` | `Types` the vocabulary, `Data` the fixed facts, `Input`, `Grid`, then `Air`, `Tac`, `Game`, `Save`, `Bot` and `Scenery` |
| `Iron.Rules.Tac` | `State`, `Terrain`, `Sight`, `Deploy`, `Orders`, `Turns`: the ground battle in the order to read it |
| `Iron.Draw` | `Pixels`, `Canvas`, `Font`, `Model`, `Art`: the renderer and sprites; `Screen`, `Screens`, `AirView`, `TacView` |
| `Iron.System` | `Run`, `Audio`, `Memory`, `Plat` and one module each for `Mac`, `Windows`, `Linux` and `Headless` |

Types used by a single module are defined in that module. Shared ones are in `Iron.Rules.Types`.

### If you are auditing it

Raw memory and calls to the system are in these places only:

- `Iron.Draw.Pixels`: the frame, a 640x360 buffer.
- `Iron.System.Plat` and the modules below it: the window, input, sound device, save file and settings.
  Structures that system libraries read are described in `Iron.System.Memory` as named, typed fields that
  cannot reach past their end.
- `Iron.System.Run`: hands the finished sound buffer to the sound device.

There is no networking code. A normal game writes one file, its save, in the usual folder for application
data. On Linux, sound goes to the default ALSA device, which PipeWire and PulseAudio desktops route to
their own mixer.

The art is modelled by `Iron.Draw.Art` when the game starts. The only image file the game's packages use is
the app icon; the pictures in `media` are only for this page.

The same seed and input always give the same game, and this version draws exactly the same frames as the
original.

### Settings for playtests

The game reads these environment variables. None of them is needed to play.

| Variable | |
|---|---|
| `IRON_SEED`, `IRON_FRAMES` | a fixed seed, and how many frames to run |
| `IRON_BOT` | 1 to 3 plays easy, normal or hard by itself; 11 to 13 also skips drawing battles |
| `IRON_LOG` | prints progress |
| `IRON_HEADLESS=1` | runs without a window; the rest only work with this |
| `IRON_SHOTS`, `IRON_SHOT_EVERY`, `IRON_OUT` | saves frames as pictures: which ones, how often, and where |
| `IRON_PCM`, `IRON_SAVE`, `IRON_SCRIPT` | a file for the sound, a save file, and a file of clicks and keys to replay |

## Building

With GHC 9.12.5 (9.10 or later should also work): `cabal run iron-meridian`, or `cabal test`.

`./build.sh` makes the release packages and lists its steps when run alone. GHC cannot build for another
system, so the Linux program is compiled on Linux, and the Windows one on Windows or under Wine.
