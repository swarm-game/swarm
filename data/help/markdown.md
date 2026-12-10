% title: Swarm Markdown
% author: Brent Yorgey

The documents in this help system, entity descriptions, scenario
descriptions, *etc.* are all written in
[Markdown](https://daringfireball.net/projects/markdown/), with a few
Swarm-specific extensions:

- Things in backticks can be tagged by putting `{=tag}`{=snippet} after the
  closing backtick.  A few special tags are recognized:
    - `{=entity}`{=snippet} denotes names of entities, like this: `tree`{=entity}.
    - `{=type}`{=snippet} denotes types, like this: `Unit + Int`{=type}.
    - Anything in backticks with no tags is assumed to be Swarm
      language code, and will be parsed and type checked, like so: `(\x. x + 2) 3`.
    - The `{=snippet}`{=snippet} tag can be used to mark raw code or verbatim
      text that should not be parsed + type checked: `3 + "hi"`{=snippet}.

- Triple backticks introduces a fenced code block, which is parsed and
  typechecked as Swarm code.

- Link targets that do not start with `http`{=snippet} are assumed to
  be internal links to other help pages.  Such links should not
  include `.md`{=snippet}.  For example, `[speedrunning
  info](speedrun)`{=snippet} results in a link like this: [speedrunning
  info](speedrun).

- A fenced code block with `toc`{=snippet} immediately following the
  opening triple backtick introduces a table of contents block, which
  should contain a list of paths to help pages (with no trailing
  `.md`{=snippet}).  It will render as a list of links, and will be
  used to determine next/previous links.  Every page in the help
  system must be transitively linked from the [index](index) via TOC
  blocks.
