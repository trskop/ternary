# Ternary

[![Haskell Programming Language](https://img.shields.io/badge/language-Haskell-blue.svg)][Haskell.org]
[![BSD3 License](http://img.shields.io/badge/license-BSD3-brightgreen.svg)][tl;dr Legal: BSD3]
[![Hackage](http://img.shields.io/hackage/v/ternary.svg)][Hackage: ternary]


## Description

__TL;DR__ Versatile implementation of three-valued logic that can be used as a
drop-in replacement for the standard `Bool` type.

[_Three-valued logic_][3vl logic] is a logic that has three distinct logical
values instead of the standard two like `Bool` has. The meaning, and axioms, of
various three-valued logics may differ slightly, see [the _Three-valued logical
operations_ section][3vl logical operations] of [`Data.Ternary` module
documentation][Data.Ternary] for details on what is provided. This
implementation recognises the following logical values:

*   `False`, `True`: Truth values with the same meaning as the values of the
    `Bool` type.

*   `Unknown`: Representing unknown, unknowable, undecidable, or irrelevant
     value.

The above values, as well as their encoding, is not the only way how
three-valued logic can be constructed. For alternative representations see
[the _Constructors and pattern synonyms_ section
][Constructors and pattern synonyms] and [the _Conversion_ section
][Conversion] of [`Data.Ternary` module documentation][Data.Ternary].


## Usage

Use cases for `Ternary` cover wide variety of applications. However, there
are few very obvious ones:

*   Those problems where _three-valued logic_ fits.

*   Anything that uses `Maybe Bool` and `Unknown` fits the semantics better
    than `Nothing`. This especially applies to cases like `Maybe (Maybe Bool)`
    where meaning of each `Maybe` denotes something else.

*   Cases where the semantics of `Ternary` data constructors fit and using a
    custom type would be overkill. This may include creation of newtypes.

For more information and code examples see [the _Usage Examples_ section
][Usage examples] of [`Data.Ternary` module documentation][Data.Ternary].


## License

The BSD 3-Clause License, see [LICENSE][] file for details.



[Hackage: ternary]:
  https://hackage-content.haskell.org/package/ternary
  "ternary package on Hackage"
[Haskell.org]:
  http://www.haskell.org
  "The Haskell Programming Language"
[LICENSE]:
  https://github.com/trskop/ternary/blob/master/LICENSE
  "License of ternary package."
[tl;dr Legal: BSD3]:
  https://tldrlegal.com/license/bsd-3-clause-license-%28revised%29
  "BSD 3-Clause License (Revised)"

[Data.Ternary]:
  https://hackage.haskell.org/package/ternary/docs/Data-Ternary.html
  "Data.Ternary module documentation"
[Constructors and pattern synonyms]:
  https://hackage.haskell.org/package/ternary/docs/Data-Ternary.html#constructors-and-pattern-synonyms
  "Data.Ternary module documentation: Constructors and pattern synonyms"
[Conversion]:
  https://hackage.haskell.org/package/ternary/docs/Data-Ternary.html#conversion
  "Data.Ternary module documentation: Conversion"
[Usage examples]:
  https://hackage.haskell.org/package/ternary/docs/Data-Ternary.html#usage-examples
[3vl logical operations]:
  https://hackage.haskell.org/package/ternary/docs/Data-Ternary.html#logic-operations
  "Data.Ternary: Three-valued logical operations"
[3vl logic]:
  https://en.wikipedia.org/wiki/Three-valued_logic
  "Wikipedia: Three-valued logic"
