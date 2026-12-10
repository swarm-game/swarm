% title: Functions
% author: Brent Yorgey

Function types
--------------

If `A`{=s} and `B`{=s} are two Swarm types, then `A -> B`{=s} is the
type of *functions* which accept a value of type `A`{=s} as input, and
return a value of type `B`{=s} as output.

The function arrow *associates to the right*, that is,
`A -> B -> C`{=s} is parsed as `A -> (B -> C)`{=s} (which also implies
that
`A -> B -> C -> D`{=s} is parsed as `A -> (B -> (C -> D))`{=s}, and so on).
`A -> B -> C`{=s} can intuitively be read as the type of a
"multi-argument function" which takes arguments of types `A`{=s} and
`B`{=s} and returns an output of type `C`{=s}; but secretly it is
really the type of a function which takes an argument of type `A`{=s}
and returns as output a *function* of type `B -> C`{=s}.  Swarm has
only one-argument functions, that is, multi-argument functions are
represented via [currying](https://en.wikipedia.org/wiki/Currying).

Properties of functions
-----------------------

Functions in Swarm are *pure*:

- Functions have no side effects (other than throwing [exceptions](langref/exceptions); see
  below).  For example, evaluating the application of a function to an
  input cannot cause a robot to move.
- The behavior of a function is deterministic (including the output,
  possible nontermination, and exceptions), depending only on the
  value of the given input.  In other words, you cannot get different
  behavior from multiple applications of the same function to the same
  input.

However, functions are *partial*:

- A function might not ever return due to infinite recursion.
- Evaluating a function might cause an [exception](langref/exceptions) to be thrown instead
  of returning an output.

Function literals
-----------------

Functions can be written using *lambda notation*. If `x`{=s} is some
[variable name](langref/lexical), and `<e>`{=s} is an expression possibly referring to `x`{=s}, then `\x. <e>`{=s}
denotes the function which accepts an input locally referred to as
`x`{=s}, and returns as its output the value of `<e>`{=s}.  For
example,  `\n. n + 1` is the function of type `Int -> Int`{=type}
which accepts a number as input and returns one more than that number
as output.

Optionally, one may also place a type annotation on the variable,
consisting of a colon followed by a type.  For example, the function
from above may also be written `\n: Int. n + 1`.

The scope of a lambda extends as far to the right as possible.  For
example, this is why `\n. n + 1` is parsed as `\n. (n+1)`{=s} rather
than `(\n. n) + 1`{=s} (which would be a type error in any case).

"Multi-argument"/curried functions may be written using nested
lambdas.  For example, `\x. \y. 2*x + y` is a function of type
`Int -> Int -> Int`{=type} which accepts two integers as input and returns
twice the first plus the second (really, of course, it accepts a
single integer `x`{=s} as input and returns a function which accepts
`y`{=s} as input and returns `2*x + y`{=s}).

Lambda notation is the *only* way to create a function value!  There
is no abbreviation or syntax sugar for defining a top-level function.
For example, to [define](langref/defs) a top-level function called `incr`{=s}, one
would write
```
def incr : Int -> Int =
  \n. n + 1
end
```

Function application
--------------------

The only way to make use of a function is to *apply* it to an input.
The syntax for function application is simple juxtaposition.  For
example, if `incr`{=s} is the function which increments its input by one,
then `incr 3`{=s} is the application of `incr`{=s} to `3`, which will
evaluate to `4`.

The function and the argument can both be more complex expressions;
for example, `(\n. n * 10) (3 + 4)` evaluates to `70`.

Functions are first-class
-------------------------

Just as in other functional languages, functions in Swarm are
first-class.  For example, functions may be passed as arguments to
other functions ("higher-order" functions); here is a
function which accepts a function as its first argument and applies it twice
to its second argument:
```
def twice : (a -> a) -> a -> a =
  \f. \x. f (f x)
end
```
Functions may also be returned as the output of a function, stored in
data structures, and assigned to variables.
