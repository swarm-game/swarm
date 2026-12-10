% title: Dir
% author: Brent Yorgey

The type `Dir`{=type} represents a *direction*; it is used, for
example, as an argument to built-in functions like `turn`, `scan`, and
`use`.

There are ten values of type `Dir`{=type}:
* `forward`, `back`, `left`, `right`, `up`, and `down` are relative directions,
  interpreted relative to the heading of the robot evaluating them.
  Relative directions can always be used by any robot.
* `north`, `south`, `east`, and `west` are absolute
  directions, interpreted relative to the world.  Absolute directions
  can only be used by robots with an equipped `compass`{=entity}.
