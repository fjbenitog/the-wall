# The Wall

A brick-breaker game in Scala, drawn with Java2D primitives, with synthesised sound effects and MIDI music.

Break every brick to clear the stage: three hand-made stages, then endless generated ones. Some bricks need
several hits, steel ones never break, and some hide a power-up: laser, multi-ball, sticky paddle or longer
paddle. Each stage is set in a city: London, Paris, Rome, Barcelona, Sydney and New York.

## Download

Get the latest version for your system from the [Releases](../../releases) page:

| System | File | How to start it |
|---|---|---|
| Windows | `the-wall-…-windows-x64.zip` | Unzip it and run `The Wall.exe` |
| macOS (Apple Silicon) | `the-wall-…-macos-arm64.dmg` | Drag the app to Applications. It isn't signed by Apple, so the first time right-click it and choose Open |
| Linux (Debian, Ubuntu) | `the-wall_…_amd64.deb` | `sudo apt install ./the-wall_…_amd64.deb`, then find The Wall in the Game menu |
| Linux (any) | `the-wall-…-linux-x64.tar.gz` | Unpack it and run `the-wall/bin/the-wall` |

Each one has its own Java inside: nothing else to install. The `native-experimental` files are native builds
(GraalVM) that start instantly, but are still experimental.

## How to play

- Move the paddle with the arrow keys (press K on the title screen to choose other keys). Holding a key speeds it up.
- SPACE launches the ball, releases it from the sticky paddle, or fires the laser.
- P pauses, M turns the music on or off, ESC goes back to the title screen.
- You start with the paddle in play and 3 spares (shown at the top). Don't let the ball fall!

## Building it yourself

Needs Java 21 and [sbt](https://www.scala-sbt.org/).

```
sbt run      # play
sbt test     # run the tests
```

- `packaging/jpackage.sh` builds the download for the system it runs on, into `target/dist`.
- `native/build.sh` builds a native executable with GraalVM; see `native/` and section 14 of the documentation.
- `.github/workflows/build.yml` builds everything for the three systems on every push, and publishes a release
  when a tag like `v1.0.0` is pushed.

## Documentation

[docs/architecture.pdf](docs/architecture.pdf) explains how the game is built: the Elm architecture, the pure
core and the imperative shell, every class and what it does, with diagrams.

## Licence

The code is under the [GNU General Public License v3.0](LICENSE).

The city backgrounds are pixel-art versions of photos from Wikimedia Commons, under their own licences
(CC BY 2.0, CC BY-SA 3.0, CC BY-SA 4.0 and public domain). Authors and licences are in
[src/main/resources/backgrounds/CREDITS.txt](src/main/resources/backgrounds/CREDITS.txt).
