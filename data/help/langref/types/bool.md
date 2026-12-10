% title: Bool
% author: Brent Yorgey

The boolean type, written `Bool`{=type}, has two values, written
`false` and `true` (the capitalization does not matter, so `False`{=snippet} and
`True`{=snippet} are also accepted).

The built-in function `if` takes a `Bool`{=type} as its first argument
and uses it to choose between two [delayed](langref/types/delay.md)
alternatives.  For example,
```
if (2 < 5) {7} {9}
```
evaluates to `7`.

The built-in operators `&&`{=s} and `||`{=s} correspond to logical AND
and OR, respectively, and the built-in `not` function performs logical
negation.
