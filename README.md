# Overloaded Records

[![Haskell Programming Language](https://img.shields.io/badge/language-Haskell-blue.svg)][Haskell.org]
[![BSD3 License](http://img.shields.io/badge/license-BSD3-brightgreen.svg)][tl;dr Legal: BSD3]
[![Hackage](http://img.shields.io/hackage/v/overloaded-records.svg)][Hackage: overloaded-records]


## Description

Overloaded records and overloaded labels based on current GHC functionality,
namely [`OverloadedRecordDot`][OverloadedRecordDot] and [`OverloadedLabels`
][OverloadedLabels] language extensions.

Its design is intentionally conservative to avoid future compatibility issues.


## Usage Example

```haskell
import Data.OverloadedRecords

data V3 a = V3
    { x :: a
    , y :: a
    , z :: a
    }

toTriple :: HasFields r ["x" ::: a, "y" ::: a, "z" ::: a] => r -> (a, a, a)
toTriple r = (r.x, r.y, r.z)
```

```
λ> toTriple (V3 1 2 3)
(1,2,3)
```


## License

The BSD 3-Clause License, see [LICENSE][] file for details.


## Contributions

Contributions, pull requests and bug reports are welcome! Please don't be
afraid to contact author using GitHub or by e-mail.


## Related Work

* [generic-lens][Hackage: generic-lens] provides an `IsLabel` instance for
  field lenses, constructor prisms, and positional lenses (requires GHC 9.6 or
  higher).

* [ruin][Hackage: ruin] (**last updated in 2016**) is a DSL for working with record
  types that also leverages `OverloadedLabels` language extension.

* [vinyl][Hackage: vinyl] (**last updated in 2022**) provides extensible records
  for Haskell with lenses using modern GHC features.


[Hackage: generic-lens]:
  https://hackage-content.haskell.org/package/generic-lens
  "generic-lens package on Hackage"
[Hackage: overloaded-records]:
  http://hackage.haskell.org/package/overloaded-records
  "overloaded-records package on Hackage"
[Hackage: ruin]:
  https://hackage.haskell.org/package/ruin
  "ruin package on Hackage"
[Hackage: vinyl]:
  https://hackage.haskell.org/package/vinyl
  "vinyl package on Hackage"
[Haskell.org]:
  http://www.haskell.org
  "The Haskell Programming Language"
[LICENSE]:
  https://github.com/trskop/overloaded-records/blob/master/LICENSE
  "License of overloaded-records package."
[tl;dr Legal: BSD3]:
  https://tldrlegal.com/license/bsd-3-clause-license-%28revised%29
  "BSD 3-Clause License (Revised)"

[OverloadedLabels]:
  https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_labels.html
  "OverloadedLabels GHC language extension"
[OverloadedRecordDot]:
  https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_record_dot.html
  "OverloadedRecordDot GHC language extension"
