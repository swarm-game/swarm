% title: Commands
% author: Brent Yorgey

Values of type `Cmd T`{=s} are known as *commands*.  If `T`{=s} is any
type, a value of type `Cmd T`{=s} represents an imperative program
describing a sequence of robot operations that eventually results in a
return value of type `T`{=s}.

Primitive commands
------------------

* `pure`, with type `a -> Cmd a`{=type}, produces a command which has
  no effects and simply returns the given value.  For example,
  `pure 5 : Cmd Int` represents a command that simply returns `5`
  and does nothing else.

* There are many built-in primitives that produce
  commands; for example, `move`, `turn`, `scan`, `drill`, `make`,
  `equip`, and so on.

Sequencing commands
-------------------



Binding intermediate results
----------------------------


