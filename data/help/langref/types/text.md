% title: Text
% author: Brent Yorgey

The `Text`{=type} type represents sequences of zero or more characters
(*i.e.* Unicode codepoints).

Text literals
-------------

As mentioned in the [section on lexical structure](langref/lexical),
literal `Text`{=type} values can be written enclosed in double quotes.
For example, `"hello world"` is a value of type `Text`{=type}.  The
empty `Text`{=type} value, with zero characters, is written `""`.

Text operations
---------------

There are several built-in operations on `Text`{=type} values,
although the set of operations is somewhat impoverished when compared
to many general-purpose languages.

* Two `Text`{=type} values can be concatenated using the `++`{=s}
  operator.  For example, `"hel" ++ "lo" == "hello"`.

* The built-in function `chars : Text -> Int` returns the length
  (*i.e.* the number of characters) of the given `Text`{=type} value.

  It is always the case that `chars (t1 ++ t2) == chars t1 + chars t2`{=s}.

* `split : Int -> Text -> Text * Text` splits a given `Text`{=type}
  value at the given index.  For example, `split 3 "hello" == ("hel", "lo")`.

  More formally, for all `Text`{=type} values `s1`{=s} and `s2`{=s},
  we have `(s1,s2) == split (chars s1) (s1 ++ s2)`{=s}.

  Also, `split n t == (t, "")`{=s} when `n >= chars t`{=s}, and
  `split n t == ("", t)`{=s} whenever `n <= 0`{=s}.  It is always the
  case that if `split n t == (t1, t2)`{=s}, then `t1 ++ t2 == t`{=s}.

* `charAt : Int -> Text -> Int` returns the codepoint of the character
  at the given index (the first character has index `0`).  For
  example, `charAt 3 "hello" == 108`.  `charAt` throws an exception if
  given an out-of-range index.

* `toChar : Int -> Text` converts a codepoint into a singleton
  `Text`{=type} value.  For example, `toChar 108 == "l"`.  `toChar`
  throws an exception if given an `Int`{=type} which is not a valid
  Unicode codepoint.

Formatting and reading
----------------------

* `format : a -> Text` converts a value of any type into a
  `Text`{=type} representation.  For example, `format (2 + 3) == "5"`,
  and `format format == "format"`.

* `read` takes as arguments a `Type`{=type} literal and a
  `Text`{=type} value, and attempts to parse the given text into a
  value of the requested type.  For example, `read @Int "5" == 5`.
  `read` is a partial left inverse to `format`:
  `read @T (format e) == e` will always either evaluate to `True` or
  throw an exception.

  The given text value may optionally be prefixed with an arbitrary
  string followed by a colon, which will be stripped before attempting
  to read the value.  For example, `read @Int "number: 5" == 5`.  This
  feature is intended to be used in conjunction with the `print`
  command, which causes values to be printed on `paper`{=entity}
  entities.  As an exception, however, a text value beginning with a
  double quote character will only be read as `Text`{=type}, even if
  it contains a colon.

  Unlike `format`, `read` [does not currently support all
  types](https://github.com/swarm-game/swarm/issues/2232). In
  particular, it does not
  support function types, delay types, command types, or `Type`{=type}.

  `read` throws an exception if:
    - The provided text does not successfully parse as a value of the
      given type
    - The given type is not supported
