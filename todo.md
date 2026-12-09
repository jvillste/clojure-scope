- Create a new text component that initially renders and empty node,
  but starts a thread that renders the given text into an image and
  puts that image into the components state reciding in a
  dependable-atom. When the image is ready, the component should
  render the image instead. This should keep zooming smooth because
  the main thread is not bocked by text rendering. Use a threadpool
  that has one thread per available cpu core.
- Cull rendered labels to nodes that are visible on the screen
