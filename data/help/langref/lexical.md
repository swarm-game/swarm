% title: Lexical structure
% author: Brent Yorgey

We begin by defining things with nontrivial lexical structure.

Comments and whitespace
-----------------------

In general, whitespace acts as a separator between tokens and is
ignored (except in the case of whitespace inside a text literal).

Single-line comments begin with `//`{=snippet} and continue until the
first newline character.

Multi-line comments are enclosed within `/*`{=snippet} and
`*/`{=snippet}.  Multi-line comments may not be nested.

Text literals
-------------

Text literals begin and end with a double quote character, and may
contain escape sequences beginning with `\`{=snippet}.  Specifically,
each character in a text literal is parsed by the megaparsec
`charLiteral`{=snippet} parser, which uses the rules for character
literals defined in the [Haskell language
report](https://www.haskell.org/definition/haskell2010.pdf).  For
example, this includes standard things such as `\\`{=snippet},
`\n`{=snippet}, and `\t`{=snippet}, but also more exotic things like
`\BEL`{=snippet} or `\x243`{=snippet}.

Numeric literals
----------------

Numeric literals may optionally be prefixed by a minus sign, and may
be written:
* in decimal, as a sequence of one or more decimal digits (`0`-`9`),
* in binary, as `0b`{=snippet} followed by one or more binary digits
  (`0` or `1`),
* in octal, as `0o`{=snippet} followed by one or more octal digits (`0`-`7`),
* in hexadecimal, as `0x`{=snippet} followed by one or more
  hexadecimal digits (`0`-`9`, `a`{=snippet}-`f`{=snippet}, `A`{=snippet}-`F`{=snippet}).

Identifiers
-----------

In general, an identifier is a sequence of one or more characters
which:
* begins with either a letter or an underscore
* may contain letters, digits, underscores, and single quotes

Of course, reserved keywords may not be used as identifiers.  For a
full list of reserved words, XXX.  In addition:

* Names of type synonyms must begin with an uppercase letter.
* Names of type variables must begin with a lowercase letter.
* Type variable names may not be the same as a reserved keyword, even
  when compared case-insensitively.  For example, `int`{=snippet} may not be
  used as a type variable since `Int`{=type} is a reserved word.

XXX capitalization doesn't matter for reserved words?  e.g. `false` vs `False`
