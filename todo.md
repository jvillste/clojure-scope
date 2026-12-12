# group layout and filter tabs
- lets's have tab pages for group layout and filters.
- the tab headers are buttons just like the current group layout
  button. Let's just add "filters" button to represent the filters
  tab.
- each tab can have separate set of chips

## group layout tab
- The group layout tab controls what tags and namespaces define the
  groups that are used for the layout.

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
