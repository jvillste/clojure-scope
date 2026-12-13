- ignore "show only cart" when cart is empty

- remove the source tab and show the source code at the right side of
  the var list in the cart tab.

# search box stye
- remove background from the searchbox and only draw the eges as a
  line
- make the searchbox have the same height as chips and buttons

# new chip kinds
- add filters and groups for the forms that define the vars. It should
  be possible to show only "defn" forms and no "def" or "defmacro"
  forms.
- add filters and groups for public and private vars

# var visualization
- render vars so that the defining form (def, defn, defmacro etc.) is
  shown before the var name
- render vars so that private/public status is shown as string
  "public" or "private" before the namespace name
- render namespaces so that the number of vars in the namespace is
  shown after the nameacpace name
- render vars so that the number of source code lines lines defining
  the var, the number of it's dependencies and the number of it's
  dependents are shown. Show them as string after the var name.
  Separate the numbers with dashes. For example: "10/1/3"

# visualization tab
- add visualization tab that lets the user toggle if:
  - labels are shown for vars
  - namespaces are shown for vars
  - line count and dependency counts are shown for vars

# live layout tuning
- add a slider to the visualization tab that changes the layout
  simulation parameters so that the groups are laid out closer or
  further apart from each other. When the parameter changes, the
  simulation should start running starting from the current layout
  with zero temperature until it settles. The graph should be animated
  on the screen while the simulation runs. The parameter changes live
  when the user drags the slider.
