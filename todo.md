- add namespace clojure-scope.state. It should contain dependable-atom
  "state-atom" and an atom "file-name". The default file name is
  "state.edn" Add clojure-scope.state/save-state! that writes the
  state atom contents to an edn file named after file-name. Add
  clojure-scope.state/swap-and-save! that swaps the state atom and
  writes the new state into the file.
- load the state from the file when spring-view is started
- use clojure-scope.state/swap-and-save! to store the tags.
