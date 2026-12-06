# Unicode tables

`casefold.h` and `name2ctype.h` are CRuby 4.0.9's
`enc/unicode/17.0.0/casefold.h` and `enc/unicode/17.0.0/name2ctype.h`,
unmodified (Unicode 17.0.0, Unicode Emoji 17.0). `build.rs` puts this
directory ahead of the submodule's `onigmo/enc/unicode/` (Unicode 12.1)
on the include path, so `onigmo/enc/unicode.c` compiles against them, and
reads `UNICODE_VERSION` / `UNICODE_EMOJI_VERSION` from their
`ONIG_UNICODE_VERSION_STRING` / `ONIG_UNICODE_EMOJI_VERSION_STRING`.

To follow a newer CRuby, copy the two files from its
`enc/unicode/<version>/` over these.
