% title: Unit
% author: Brent Yorgey

The unit type, written `Unit`{=type}, has only a single value, written
`()`.

The unit type is often used as the return type for a
[command](langref/types/command) that is "void", i.e. does not return
any interesting information.  Since there is only one possible value
of type `Unit`{=type}, it is completely uninformative.  For example,
the type of `move` is `Cmd Unit`{=type}.
