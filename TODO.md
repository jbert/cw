- rework drawing, then back to slime branch

- need a better way to handle drawing
  - DONE drawers need a richer API
  - DONE drawLine
  - DONE offer drawRect
    - DONE fallback implementation over drawLine
  - DONE fill sdlRect conversion (w and h?)
  - DONE drawFilledRect
  - DONE drawCircle
    - DONE fallback implementation over drawLine
  - drawFilledCircle
  - all taking a colour _name_

- move to sdl2-gfx
  - provides Pos, Color, line etc

  - DONE make this API a typeclass
  - DONE implement for SDL

  - NO done in reader monad to ask for config (width/height)

- map:
  - DONE draw sources
  - create slime depthmap
    - amount of slime over terrain

- Have some kind of random terrain generation
  - delete perlin code?

- highlight selected button?

- ButtonCancel (space) drawn at bottom (only when mode is not None)

- label buttons with text

- redo the text placement using toSDLRect
  - rename toSDLRect?

- add slime source points
  - part of a 'Map'
  - Map defines:
    - HeightMap
    - sources
    - base location

- work out how to draw slime
  - colour intensity of depth

- work out how to get slime to spread
  - cellular automata?
    - spread it out when you have "enough" stacked up for it to tick over to the adjacent cell

- draw base

- draw lines from "close enough" relays to base

- and to each other

- don't just draw them, represent them
