% title: Int
% author: Brent Yorgey

The `Int`{=type} type has arbitrary-precision integers
(including positive, negative, and zero) as its values.  For example,
`0`, `76`, `-359`, and `12345678901234567890123456789` are all values
of type `Int`{=type}.

As mentioned in the [section on lexical structure](langref/lexical),
besides standard decimal notation, integer values can also be written in binary, octal,
or hexadecimal notation by prefixing `0b`{=s}, `0o`{=s}, or
`0x`{=s}, respectively.  For example, `0b1111`, `0o17`, `15` and
`0xf` all denote the same value.  The negative sign, if any, goes
before the prefixes.  For example, `-12 == -0xc`.

Arithmetic
----------

Swarm supports various built-in arithmetic operations:

* Unary negation is written with `-`{=s}.  Technically, there are no
  negative integer literals, only a unary negation operator applied to
  a nonnegative literal.
* Addition, subtraction, multiplication, and exponentiation are written with
  `+`{=s}, `-`{=s}, `*`{=s}, and `^`{=s} respectively.
* Integer division is written using `/`{=s}, and yields the quotient
  rounded towards negative infinity.  For example, for positive `b`{=s}, `a / b`{=s} yields the unique value `c`{=s} such
  that `0 <= a - c*b < b`{=s}.  Dividing by zero causes an exception
  to be thrown.
