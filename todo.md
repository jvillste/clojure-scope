- Create "async-image" component initially renders and empty node, but
  starts a thread that renders the given scene graph into an image and
  puts that image into the components state reciding in a
  dependable-atom. When the image is ready, the component should
  render the image instead. Use that for the node labels. This should
  keep zooming smooth because the main thread is not bocked by text
  rendering. Use a threadpool that has one thread per available cpu
  core for rendering the images.
- Cull rendered labels to nodes that are visible on the screen
- add namespace clojure-scope.state. It should contain dependable-atom
  "state-atom" and an atom "file-name". The default file name is
  "state.edn" Add clojure-scope.state/save-state! that writes the
  state atom contents to an edn file named after file-name. Add
  clojure-scope.state/swap-and-save! that swapts the state atom and
  writes the new state into the file.
- use clojure-scope.state/swap-and-save! to store the tags.
