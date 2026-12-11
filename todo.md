# parent tags
- allow tags to have tags. Those are called "parent tags".
- When listing tags, show them hierarchically. A tag can show up many
  times if it has many parent tags.
- When a parent tag is selected, show all nodes that have that tag or
  any tag that is tagged with it transitively.
- update state.edn and tag feature tags with new "feature" tag. Do
  other similar tag grouping if you see it appropriate.

# namespaces
- list namespaces at the bottom of the screen like tags
- allow selecting a namespace and then render only the nodes belonging
  to that namespace

# group layout
- implement a group layout mode in which nodes are grouped and each
  group is laid out separatelly with the current spring layout, then
  groups are laid out with the spring layout so that there are edges
  between groups if vars in a group refer to vars in the other group.
- groups can be parent tags or namespaces
- add "group layout" button to the ui. When it is pushed the user must
  next select a parent tag or a namespace and then the group layout is
  applied by grouping the vars accordingly. When the group layout
  button is pressed again, the regular monolithic layout is applied.
- when a namespace is selected, all namespaces are threated as groups.
- when a parent tag is selected for group layout, the groups are the
  leaf tags in the tag hierarchy below the parent tag.
- when a var belongs to multiple groups, choose one group arbitrarily
