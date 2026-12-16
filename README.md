# Estones

Estones (**E**macs **S**tones) is a package for GNU Emacs that allows you to play
the game of go.

You can play both local games as well as play and follow remote games at
https://online-go.com (OGS), although support for that is quite experimental at
the moment.

The board is rendered as SVG, so this isn't suitable for those who use emacs
from the terminal. I used to have some code which rendered a board with unicode
characters, but have since deleted that. If I can figure out a nice way to
represent all various stone states in unicode, I may add that back as an option.

![Screenshot of a go game played in estones](img.png)

## Installation

It isn't on _MELPA_ yet, but you can install it directly from Github. Either
install directly to quickly try it out:

```
M-x package-vc-install RET https://github.com/j4cobgarby/estones RET
```

Or (probably better long term), add something like this to your config:

```elisp
(use-package estones
  :vc (:url "https://github.com/j4cobgarby/estones"))
```

## Features

Right now, the following works pretty well:
 - Creating and playing moves in local games.
 - Any board size from 2--25.
 - Agreeing on dead stones after both players pass, for local games.
 - Finding ongoing OGS games.
 - Playing moves in ongoing OGS games, with some caveats:
   * No support yet for queuing for new OGS games,
   * or for agreeing on dead stones in OGS games

## Future Plans

I want to get the OGS support working a lot more cleanly, so that you can use
estones as your only OGS client.

As well as that, I plan to add integration for local go engines, to:
 - Analyse games and positions
 - Overlay heatmaps of estimated territory control
 - Play games against the computer
 
If you want to help add any new features or fix any current bugs, you're most
welcome to contribute!

## AI Usage/Disclosure

Since this is a "for-fun" project, I'm not using AI to write any code at all,
and I'd appreciate (though cannot force) that if anyone does wish to contribute,
they also avoid contributing AI-authored code.

That said, I did consult Claude to figure out how Emacs multi-file packaging
works.
