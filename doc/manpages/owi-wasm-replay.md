[owi](owi.md) › [owi wasm](owi-wasm.md) › **owi wasm replay**

# owi wasm replay

## Help

```text
NAME
       owi-wasm-replay - Replay a module by replacing symbols with concrete
       values from a model.

SYNOPSIS
       owi wasm replay [OPTION]… FILE

ARGUMENTS
       FILE (required)
           source file

OPTIONS
       --entry-point=FUNCTION
           entry point of the executable

       --invoke-with-symbols
           Invoke the entry point of the program with symbolic values instead
           of dummy constants.

       --malloc-zero=MODE (absent=both)
           What malloc(0) returns, C allows either: unique returns a unique
           pointer (as glibc), null returns NULL, and both explores both.

       --replay-file=FILE (required)
           Which replay file to use

       -u, --unsafe
           skip typechecking pass

COMMON OPTIONS
       --bench
           enable benchmarks

       --color=WHEN (absent=auto)
           Colorize the output. WHEN must be one of auto, always or never.

       --help[=FMT] (default=auto)
           Show this help in format FMT. The value FMT must be one of auto,
           pager, groff or plain. With auto, the format is pager or plain
           whenever the TERM env var is dumb or undefined.

       -q, --quiet
           Be quiet. Takes over -v and --verbosity.

       -v, --verbose
           Increase verbosity. Repeatable, but more than twice does not bring
           more.

       --verbosity=LEVEL (absent=warning or OWI_VERBOSITY env)
           Be more or less verbose. LEVEL must be one of quiet, error,
           warning, info or debug. Takes over -v.

       --version
           Show version information.

EXIT STATUS
       owi wasm replay exits with:

       0   on success.

       123 on indiscriminate errors reported on standard error.

       124 on command line parsing errors.

       125 on unexpected internal errors (bugs).

ENVIRONMENT
       These environment variables affect the execution of owi wasm replay:

       OWI_VERBOSITY
           See option --verbosity.

BUGS
       Email them to <owi.wildcat119@passmail.com>.

SEE ALSO
       owi(1)
```
