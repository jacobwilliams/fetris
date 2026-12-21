# fetris

A falling-block puzzle game written in modern Fortran, with a Qt 6 GUI through
[qt-fortran](https://github.com/jacobwilliams/qt-fortran).

![fetris](media/screenshot.png)

## Building and running

All the tools (gfortran, fpm, Qt 6, a C++ compiler, pkg-config, Python) come
from conda-forge through [pixi](https://pixi.sh):

```sh
pixi install
pixi run build     # fetch qt-fortran and build everything
pixi run run       # play
pixi run test      # run the tests (headless)
```

`pixi run run --screenshot shot.png` plays a short scripted opening, saves an
image of the window and exits (add `QT_QPA_PLATFORM=offscreen` to do it
without a display). That is how [media/screenshot.png](media/screenshot.png) is
made:

```sh
QT_QPA_PLATFORM=offscreen pixi run run --screenshot "$PWD/media/screenshot.png"
```

The build tasks go through qt-fortran's helper script
(`build/dependencies/qt-fortran/tools/fpm_qt.py`), which gives fpm the C++
compiler and Qt's include and library paths.

## Controls

| Key | Action |
|-----|--------|
| Left / Right | move (hold to repeat) |
| Down | soft drop |
| Space | hard drop |
| Up or X | rotate clockwise |
| Z | rotate counterclockwise |
| C or Shift | hold |
| P or Esc | pause |
| Enter | new game, after game over |
| Ctrl+N | new game |

The high score is saved between sessions.

## Layout

| Path | Contents |
|------|----------|
| [src/fetris_game.f90](src/fetris_game.f90) | the game rules: board, pieces, rotation with wall kicks, gravity, lock delay, line clears, scoring, hold, piece queue. No GUI code, so it can be tested on its own. |
| [app/main.f90](app/main.f90) | the window: drawing with `QPainter`, keyboard input, the frame timer, menus, saved high score |
| [test/test_game.f90](test/test_game.f90) | tests of the game rules |

## See also

* [tetran](https://github.com/lewisjb/tetran): Tetris-style game written in FORTRAN-95
* [blocktran](https://github.com/fortran-gaming/blocktran): Falling-block object-oriented Fortran game, resizable playfield