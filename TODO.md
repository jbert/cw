- DONE work out data flow for updating state based on input

- DONE draw circle around last mouse click

- DONE centre the circle

- DONE push SDL config into Reader monad
  - reader and state
  - so "load font" can load path+font name from reader

- DONE fix aspect ratio
- DONE add info bar
- NO no drawing in info bar
- DONE create buttons in info bar
- DONE pull drawRect up to UI layer as a Drawable
- DONE have Scene.mk persist the ui
  - how do we draw different button state?

- DONE why does button only work once
  - YES maybe a debug logging issue?

- DONE have "last pressed button" state
- DONE controls whether click draws square or circle
- DONE keyboard shortcuts (1/2) for buttons in info bar
- DONE accumulate drawables
- DONE snap drawables to grid
- DONE remove Pt from Building
- DONE inject size into grid, match with drawing size

- DONE parameterise grid on entity type
- DONE share grid code for heightmap
- DONE heightmap
  - DONE hardcode initially
  - serialise/deserialise to file?
  - DONE on different grid size
- DONE draw heightmap
  - DONE filled rectangle on grid scale
  - can we add/do we want contour lines?

- DONE overdraw the heightmap rectangles to avoid edges
  - DONE or round-up width+height somehow?

- DONE implement "make heightmap from function" (UI.Pt -> Double)
  - test with a couple of funcs

- DONE implement perlin data structure
  - DONE partially apply to get function suitable for mkFunc ctor

- generate heightmap (tuned perlin noise)?
  - perlin:
    - DONE choose a grid
    - DONE generate a random vector for each grid point
    - DONE within the grid, for each corner, take dot product of vector from that corner with the
      vector of the corner
    - DONE sum these values
    - DONE normalise to 0->1
  - always zero at grid points
  - smoothing?
  - https://rtouti.github.io/graphics/perlin-noise-algorithm
    - FBM?
  - DONE simple Island heightmap

- highlight selected button?

- DONE add 'None' buildingMode (Nothing)
  - DONE Space sets None
  - ButtonCancel drawn at bottom (only when mode is not None)

- label buttons with text

- redo the text placement using toSDLRect
  - rename toSDLRect?
