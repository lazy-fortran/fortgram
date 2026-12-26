# fortgram

Grammars of programming languages, described in standard Fortran. MIT license, no dependencies. In work.

The rules stay in the notation of the language standard. A language is an expression: an edition of a standard, with features taken away, added or
restricted.

```fortran
core = fortran(2023) - COARRAYS - POINTERS &
    .only. [character(len=80) :: 'attr-spec = ALLOCATABLE', 'attr-spec = INTENT ( intent-spec )']
```

| Operation | Meaning |
|---|---|
| `fortran(2018)` | the rules that are valid in this edition |
| `g + rules` | more ways to read a rule |
| `g - 'where-stmt POINTER'` | without these rules, words, signs and names, without everything that needs them, and without what nothing needs any more |
| `g - ['attr-spec = POINTER']` | without these ways to read a rule |
| `g .only. rules` | the rules named there are read in these ways only |
| `used(g)` | without all rules that nothing needs |
| `without_missing(rules, g)` | only the rules that exist in `g`, for changes written once for several editions |
| `check(g)` | rules that are missing, unreachable or doubled |
| `changes(a, b)` | what an edition or dialect adds and takes away |

A grammar is written as tables for a parser, such as the one of [FortFront](https://github.com/lazy-fortran/fortfront).

## From the standard to the rules

`rules_from_text` finds the rules in the text of a standard. For Fortran it reads all editions from 90 to the draft of 2028. Its rules of Fortran 2023 are
the same as the list that FortFront was tested with. The drafts are downloaded by
[a script](https://github.com/lazy-fortran/standard/blob/main/drafts/download.sh) and are not part of any repository.

## Next

1. C as a second language, with rules that depend on names declared as types.
2. Random sentences of a grammar for [fortfuzz](https://github.com/lazy-fortran/fortfuzz).
3. Code for each rule as a second output beside the tables, if a trial in FortFront shows a clear gain.

The [design of the toolchain](https://github.com/lazy-fortran/.github/blob/main/TOOLCHAIN.md) shows where fortgram stands.
