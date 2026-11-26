# How to deal with repetitive package names?

For example, `sb-alien` is `:use`d by `sb-manual` so that the
section docstrings need not fully qualify with `sb-alien:` a
thousand times. In the generated Texinfo, this can be a tad
confusing. In output formats with links (e.g. HTML from PAX), this
is clearly preferable.

Nicknames, maybe?

PAX already has a solution for this: when documenting a section, it
binds *PACKAGE* to the package that was in effect at DEFSECTION-time.
Is that logic not good enough? Do we want to see fully qualified
symbol names in some cases and not in others?

# Undocumented contribs

- sb-capstone
- sb-cltl2
- sb-executable
- sb-gmp
- sb-perf
- sb-rt
- sb-spfr

# Document LDB commands?
