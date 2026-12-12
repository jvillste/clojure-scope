# group layout and filter tabs
- lets's have tab pages for group layout and filters.
- the tab headers are buttons just like the current group layout
  button. Let's just add "filters" button to represent the filters
  tab.
- each tab can have separate set of chips
- clicking tha graph background or hitting esc must not clear the
  selected groups or filters. Instead each tab should have a "clear"
  button that clears all chip selections on that tab.

## group layout tab
- The group layout tab controls what tags and namespaces define the
  groups that are used for the layout.
- when no chips are selected, the monolithic layout that contains all
  vars is created instead.

## filters tab
- the filters tab defines how vars are filtered based on the selected
  tags and namespaces.
- Only the vars that have all selected tags or namespaces are visible
  on the layout.
- if no chips are selected, all vars in the visible groups are
  visible.
- When a chip is shift clicked, it is "disabled", and all vars that
  have that chip are hidden.
- disabled chips are drawn with gray background
- shift clicking a disabled chip makes it unselected.
- clicking a disabled click makes it selected.

# selected var
- when a var is selected, it does not affect the var visibility on the
  graph. It only adds new tab "selected var", that shows the vars tags
  and source code as before.

# cart
- multiple vars can be selected with command-clicking
- dragging a box over vars selects only those vars. If command is
  down, the vars are added or removed from the selection.
- when vars are selected, the selected vars are listed on the right
  edge of the graph in a "chart" view.
- one of the vars in the chart is selected in the chart and that is
  the one whose source code and tags are shown in the "selected var"
  tab.
