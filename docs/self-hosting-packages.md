# Self-hosting package list

AIHC is self-hosting when it can compile itself. The table below gives every
package that aihc plans for the `aihc` executable, and `aihc` itself last.
A package comes after all of its dependencies.

`scripts/update-self-hosting-packages.sh` writes this file with
`aihc plan bin/aihc --executable aihc`.
The plan uses the default flags of aihc and the flags of `cabal.project`.
The weekly
[Generated Reports](../.github/workflows/generated-reports-update.yml)
workflow runs the script.

The table does not include the aihc core libraries, because they come with
aihc. The "Source" column is `hackage:REVISION` for a Hackage release at a
cabal file revision, or `local:PATH` for a package in this repository.

## Packages

| Package | Version | Source | Dependencies |
| ------- | ------- | ------ | ------------ |
| OneTuple | 0.4.3 | hackage:0 |  |
| array | 0.5.8.0 | hackage:2 |  |
| assoc | 1.1.1 | hackage:2 |  |
| atomic-counter | 0.1.2.4 | hackage:0 |  |
| base-compat | 0.15.0 | hackage:0 |  |
| base-orphans | 0.9.4 | hackage:0 |  |
| call-stack | 0.4.0 | hackage:0 |  |
| character-ps | 0.1 | hackage:0 |  |
| colour | 2.3.7 | hackage:0 |  |
| ansi-terminal-types | 1.1.3 | hackage:0 | colour |
| ansi-terminal | 1.1.5 | hackage:0 | ansi-terminal-types, colour |
| deepseq | 1.5.2.0 | hackage:0 |  |
| bytestring | 0.12.2.0 | hackage:1 | deepseq |
| appar | 0.1.8 | hackage:0 | bytestring |
| base16-bytestring | 1.0.2.0 | hackage:1 | bytestring |
| base64-bytestring | 1.2.1.0 | hackage:1 | bytestring |
| containers | 0.7 | hackage:0 | array, deepseq |
| binary | 0.8.9.3 | hackage:0 | array, bytestring, containers |
| cereal | 0.5.8.3 | hackage:0 | array, bytestring, containers |
| commutative-semigroups | 0.2.0.2 | hackage:0 | containers |
| cryptohash-md5 | 0.11.101.0 | hackage:6 | bytestring |
| cryptohash-sha256 | 0.11.102.1 | hackage:6 | bytestring |
| data-clist | 0.2 | hackage:1 | deepseq |
| data-default | 0.8.0.2 | hackage:0 | containers |
| data-default-class | 0.2.0.0 | hackage:0 | data-default |
| dlist | 1.0 | hackage:2 | deepseq |
| erf | 2.0.0.0 | hackage:0 |  |
| ghc-bignum | 1.3 | hackage:0 |  |
| groups | 0.5.3 | hackage:0 |  |
| half | 0.3.3 | hackage:3 | binary, deepseq |
| haskell-lexer | 1.2.1 | hackage:0 |  |
| integer-gmp | 1.1 | hackage:0 | ghc-bignum |
| integer-logarithms | 1.0.5 | hackage:0 | array |
| libyaml-clib | 0.2.5 | hackage:0 |  |
| microlens | 0.5.0.0 | hackage:0 |  |
| network-byte-order | 0.1.10 | hackage:0 | bytestring |
| parser-combinators | 1.3.1 | hackage:0 |  |
| pretty | 1.1.3.6 | hackage:0 | deepseq |
| primes | 0.2.1.0 | hackage:0 |  |
| ram | 0.22.1 | hackage:0 | bytestring, deepseq |
| split | 0.2.5.1 | hackage:0 |  |
| splitmix | 0.1.3.2 | hackage:0 | deepseq |
| stm | 2.5.3.1 | hackage:1 | array |
| tagged | 0.8.11 | hackage:0 | deepseq |
| boring | 0.2.2.1 | hackage:1 | tagged |
| terminal-size | 0.3.4 | hackage:1 |  |
| terminfo | 0.4.1.7 | hackage:0 |  |
| text | 2.1.5 | hackage:0 | array, binary, bytestring, deepseq |
| blaze-builder | 0.4.4.1 | hackage:0 | bytestring, text |
| mime-types | 0.1.2.2 | hackage:0 | bytestring, containers, text |
| prettyprinter | 1.7.2 | hackage:0 | text |
| prettyprinter-ansi-terminal | 1.1.4 | hackage:0 | ansi-terminal, prettyprinter, text |
| regex-base | 0.94.0.3 | hackage:0 | array, bytestring, containers, text |
| regex-pcre-builtin | 0.95.2.3.8.44 | hackage:7 | array, bytestring, containers, regex-base, text |
| th-abstraction | 0.7.2.0 | hackage:0 | containers |
| th-compat | 0.1.7 | hackage:0 |  |
| time | 1.14 | hackage:1 | deepseq |
| cookie | 0.5.1 | hackage:0 | bytestring, data-default-class, deepseq, text, time |
| time-hourglass | 0.3.0 | hackage:0 | deepseq |
| transformers | 0.6.3.0 | hackage:2 |  |
| StateVar | 1.2.2 | hackage:0 | stm, transformers |
| contravariant | 1.5.6 | hackage:0 | StateVar, transformers |
| distributive | 0.6.3 | hackage:0 | tagged, transformers |
| barbies | 2.1.1.0 | hackage:0 | distributive, transformers |
| indexed-traversable | 0.1.5 | hackage:0 | array, containers, transformers |
| comonad | 5.0.10 | hackage:0 | containers, distributive, indexed-traversable, tagged, transformers |
| bifunctors | 5.6.3 | hackage:1 | assoc, comonad, containers, tagged, th-abstraction |
| microlens-th | 0.4.3.18 | hackage:1 | containers, microlens, th-abstraction, transformers |
| mtl | 2.3.2 | hackage:1 | transformers |
| exceptions | 0.10.12 | hackage:2 | mtl, stm, transformers |
| bimap | 0.5.0 | hackage:0 | containers, deepseq, exceptions |
| os-string | 2.0.11 | hackage:1 | bytestring, deepseq, exceptions |
| filepath | 1.5.5.0 | hackage:1 | bytestring, deepseq, exceptions, os-string |
| aihc-cpp | 2.0.0.2 | hackage:0 | bytestring, containers, deepseq, filepath, text |
| ech-config | 0.0.2 | hackage:0 | base16-bytestring, bytestring, filepath, network-byte-order |
| hashable | 1.5.1.0 | hackage:0 | bytestring, containers, deepseq, filepath, os-string, text |
| case-insensitive | 1.2.2.0 | hackage:0 | bytestring, deepseq, hashable, text |
| constraints | 0.14.4 | hackage:0 | binary, boring, deepseq, hashable, mtl, transformers |
| data-fix | 0.3.4 | hackage:2 | deepseq, hashable |
| http-types | 0.12.6 | hackage:0 | bytestring, case-insensitive, text |
| parsec | 3.1.18.0 | hackage:1 | bytestring, mtl, text |
| network-uri | 2.6.4.2 | hackage:1 | deepseq, parsec, th-compat |
| pretty-show | 1.10 | hackage:0 | array, filepath, haskell-lexer, pretty, text |
| primitive | 0.9.1.0 | hackage:1 | deepseq, transformers |
| cborg | 0.2.10.0 | hackage:3 | array, bytestring, containers, deepseq, ghc-bignum, half, primitive, text |
| integer-conversion | 0.1.1 | hackage:2 | bytestring, primitive, text |
| random | 1.3.1 | hackage:0 | bytestring, deepseq, mtl, splitmix, transformers |
| QuickCheck | 2.18.0.0 | hackage:0 | containers, deepseq, random, splitmix, transformers |
| safe-exceptions | 0.1.7.4 | hackage:1 | deepseq, exceptions, transformers |
| scientific | 0.3.10.0 | hackage:0 | binary, bytestring, containers, deepseq, hashable, integer-logarithms, primitive, text |
| attoparsec | 0.14.4 | hackage:6 | array, bytestring, containers, deepseq, scientific, text, transformers |
| megaparsec | 9.8.3 | hackage:0 | array, bytestring, case-insensitive, containers, deepseq, mtl, parser-combinators, scientific, text, transformers |
| aihc-cabal-syntax | 2.0.0.0 | hackage:0 | bytestring, containers, megaparsec, parser-combinators, text |
| aihc-parser | 7.1.0.1 | hackage:0 | bytestring, containers, deepseq, megaparsec, prettyprinter, text |
| text-short | 0.1.6.1 | hackage:0 | binary, bytestring, deepseq, hashable, text |
| base16 | 2.0 | hackage:0 | bytestring, deepseq, primitive, text, text-short |
| base64 | 2.1 | hackage:0 | bytestring, deepseq, text, text-short |
| crypton | 2.3.0 | hackage:0 | base16, bytestring, deepseq, integer-gmp, primitive, ram, text |
| crypton-asn1-types | 0.4.1 | hackage:0 | base16, bytestring, time-hourglass |
| crypton-asn1-encoding | 0.11.0 | hackage:0 | bytestring, crypton-asn1-types, time-hourglass |
| crypton-asn1-parse | 0.10.0 | hackage:0 | bytestring, crypton-asn1-types |
| crypton-pem | 0.3.0 | hackage:0 | base64, bytestring, deepseq, text |
| crypton-x509 | 1.11.0 | hackage:1 | bytestring, containers, crypton, crypton-asn1-encoding, crypton-asn1-parse, crypton-asn1-types, crypton-pem, ram, time-hourglass, transformers |
| hpke | 0.4.0 | hackage:1 | base16-bytestring, bytestring, crypton, ram |
| these | 1.2.1 | hackage:3 | assoc, binary, deepseq, hashable |
| strict | 0.5.1 | hackage:1 | assoc, binary, bytestring, deepseq, hashable, text, these, transformers |
| time-compat | 1.9.9 | hackage:1 | base-orphans, deepseq, hashable, time |
| text-iso8601 | 0.1.1.2 | hackage:0 | integer-conversion, text, time, time-compat |
| transformers-compat | 0.7.2 | hackage:0 | transformers |
| microlens-mtl | 0.2.1.1 | hackage:0 | microlens, mtl, transformers, transformers-compat |
| mmorph | 1.2.2 | hackage:2 | mtl, transformers, transformers-compat |
| transformers-base | 0.4.6.1 | hackage:0 | base-orphans, stm, transformers, transformers-compat |
| monad-control | 1.0.3.1 | hackage:0 | stm, transformers, transformers-base, transformers-compat |
| lifted-base | 0.2.3.12 | hackage:0 | monad-control, transformers-base |
| unix | 2.8.8.0 | hackage:1 | bytestring, filepath, os-string, time |
| directory-ospath-streaming | 0.3 | hackage:1 | atomic-counter, deepseq, filepath, os-string, unix |
| file-io | 0.1.6 | hackage:0 | bytestring, deepseq, filepath, os-string, unix |
| directory | 1.3.11.0 | hackage:0 | file-io, filepath, os-string, time, unix |
| aihc-hackage | 0.1.0.0 | local:tooling/aihc-hackage | aihc-cabal-syntax, bytestring, containers, directory, filepath, text |
| crypton-x509-store | 1.10.2 | hackage:1 | bytestring, containers, crypton, crypton-asn1-encoding, crypton-asn1-types, crypton-pem, crypton-x509, directory, filepath, mtl, unix |
| crypton-x509-system | 1.10.2 | hackage:0 | bytestring, containers, crypton-x509, crypton-x509-store, directory, filepath, mtl |
| file-embed | 0.0.16.0 | hackage:0 | bytestring, directory, filepath |
| network | 3.2.16.0 | hackage:0 | bytestring, deepseq, directory, stm |
| crypton-socks | 0.6.2 | hackage:0 | bytestring, cereal, network |
| iproute | 1.8.0 | hackage:0 | appar, bytestring, network |
| crypton-x509-validation | 1.11.0 | hackage:1 | bytestring, containers, crypton, crypton-asn1-encoding, crypton-asn1-types, crypton-pem, crypton-x509, crypton-x509-store, data-default, iproute, mtl, ram, time-hourglass |
| process | 1.6.30.0 | hackage:0 | deepseq, directory, filepath, os-string, unix |
| optparse-applicative | 0.18.1.0 | hackage:1 | prettyprinter, prettyprinter-ansi-terminal, process, text, transformers, transformers-compat |
| tar | 0.6.4.0 | hackage:4 | array, bytestring, containers, deepseq, directory, directory-ospath-streaming, file-io, filepath, os-string, time, transformers |
| tasty | 1.5.5 | hackage:0 | ansi-terminal, containers, optparse-applicative, stm, tagged, terminal-size, transformers, unix |
| tasty-hunit | 0.10.2 | hackage:0 | call-stack, tasty |
| temporary | 1.3 | hackage:0 | directory, exceptions, filepath, random, transformers, unix |
| unix-compat | 0.7.4.1 | hackage:0 | unix |
| unix-time | 0.6.0 | hackage:0 | binary, bytestring |
| unliftio-core | 0.2.1.0 | hackage:4 | transformers |
| resourcet | 1.3.0 | hackage:0 | containers, exceptions, mtl, primitive, transformers, unliftio-core |
| unordered-containers | 0.2.21 | hackage:2 | deepseq, hashable |
| async | 2.2.6 | hackage:0 | hashable, stm, unordered-containers |
| concurrent-output | 1.10.21 | hackage:0 | ansi-terminal, async, directory, exceptions, process, stm, terminal-size, text, transformers, unix |
| config-ini | 0.2.7.0 | hackage:2 | containers, megaparsec, text, transformers, unordered-containers |
| lifted-async | 0.10.2.7 | hackage:0 | async, constraints, lifted-base, monad-control, transformers-base |
| semigroupoids | 6.0.2 | hackage:1 | base-orphans, bifunctors, comonad, containers, contravariant, hashable, tagged, transformers, transformers-compat, unordered-containers |
| utf8-string | 1.0.2 | hackage:0 | bytestring |
| uuid-types | 1.0.6.1 | hackage:0 | binary, bytestring, deepseq, hashable, random, text |
| vector-stream | 0.1.0.1 | hackage:4 |  |
| vector | 0.13.2.0 | hackage:5 | deepseq, primitive, vector-stream |
| bitvec | 1.1.6.0 | hackage:0 | bytestring, deepseq, ghc-bignum, primitive, vector |
| indexed-traversable-instances | 0.1.2.1 | hackage:0 | OneTuple, indexed-traversable, tagged, unordered-containers, vector |
| monoid-subclasses | 1.2.6.1 | hackage:0 | bytestring, commutative-semigroups, containers, primes, text, vector |
| monoidmap-internal | 0.5.2.0 | hackage:0 | containers, deepseq, monoid-subclasses |
| monoidmap | 0.2.0.0 | hackage:0 | containers, deepseq, groups, monoid-subclasses, monoidmap-internal |
| aihc-package-plan | 0.1.0.0 | local:tooling/aihc-package-plan | aihc-cabal-syntax, aihc-cpp, aihc-hackage, aihc-parser, bytestring, containers, cryptohash-sha256, deepseq, directory, filepath, megaparsec, monoidmap, text, time, transformers |
| aihc-resolve | 0.1.0.0 | local:components/aihc-resolve | aihc-parser, containers, deepseq, monoidmap, text |
| semialign | 1.4 | hackage:0 | containers, hashable, indexed-traversable, indexed-traversable-instances, semigroupoids, tagged, these, unordered-containers, vector |
| serialise | 0.2.6.1 | hackage:5 | array, bytestring, cborg, containers, half, hashable, primitive, strict, text, these, time, unordered-containers, vector |
| text-zipper | 0.13 | hackage:0 | deepseq, text, vector |
| vector-algorithms | 0.9.1.1 | hackage:0 | bitvec, bytestring, primitive, vector |
| mono-traversable | 1.0.21.0 | hackage:0 | bytestring, containers, hashable, split, text, transformers, unordered-containers, vector, vector-algorithms |
| conduit | 1.3.6.1 | hackage:0 | bytestring, directory, exceptions, filepath, mono-traversable, mtl, primitive, resourcet, text, transformers, unix, unliftio-core, vector |
| libyaml | 0.1.4 | hackage:0 | bytestring, conduit, libyaml-clib, resourcet |
| vty | 6.6 | hackage:0 | binary, blaze-builder, bytestring, deepseq, directory, filepath, microlens, microlens-mtl, mtl, parsec, stm, text, utf8-string, vector |
| vty-unix | 0.5.0.0 | hackage:0 | blaze-builder, bytestring, containers, deepseq, microlens, microlens-mtl, microlens-th, mtl, parsec, stm, terminfo, transformers, unix, utf8-string, vector, vty |
| vty-crossplatform | 0.5.0.0 | hackage:0 | vty, vty-unix |
| witherable | 0.5 | hackage:2 | base-orphans, containers, hashable, indexed-traversable, indexed-traversable-instances, transformers, unordered-containers, vector |
| aeson | 2.2.5.1 | hackage:0 | OneTuple, QuickCheck, bytestring, character-ps, containers, data-fix, deepseq, dlist, exceptions, hashable, indexed-traversable, integer-conversion, integer-logarithms, network-uri, primitive, scientific, semialign, strict, tagged, text, text-iso8601, text-short, th-abstraction, these, time, time-compat, unordered-containers, uuid-types, vector, witherable |
| aeson-pretty | 0.8.11 | hackage:0 | aeson, base-compat, bytestring, scientific, text, unordered-containers, vector |
| wl-pprint-annotated | 0.1.0.3 | hackage:2 | containers, deepseq, text |
| hedgehog | 1.5 | hackage:2 | ansi-terminal, async, barbies, bytestring, concurrent-output, containers, deepseq, directory, erf, exceptions, lifted-async, mmorph, monad-control, mtl, pretty-show, primitive, random, resourcet, safe-exceptions, stm, text, time, transformers, transformers-base, wl-pprint-annotated |
| tasty-hedgehog | 1.4.0.2 | hackage:9 | hedgehog, tagged, tasty |
| aihc-tc | 0.1.0.0 | local:components/aihc-tc | aihc-parser, aihc-resolve, containers, deepseq, hedgehog, monoidmap, tasty, tasty-hedgehog, text, transformers |
| word-wrap | 0.5 | hackage:0 | text |
| brick | 2.13 | hackage:0 | bimap, bytestring, config-ini, containers, data-clist, deepseq, directory, exceptions, filepath, hashable, microlens, microlens-mtl, microlens-th, mtl, stm, text, text-zipper, time, unix-compat, unordered-containers, vector, vty, vty-crossplatform, word-wrap |
| yaml | 0.11.11.2 | hackage:2 | aeson, attoparsec, bytestring, conduit, containers, directory, filepath, libyaml, mtl, resourcet, scientific, text, transformers, unordered-containers, vector |
| aihc-testing | 0.1.0.0 | local:tooling/aihc-testing | aeson, aihc-parser, containers, directory, filepath, prettyprinter, text, yaml |
| zlib | 0.7.1.1 | hackage:1 | bytestring |
| streaming-commons | 0.2.3.1 | hackage:0 | array, async, bytestring, directory, network, process, random, stm, text, transformers, unix, zlib |
| http-client | 0.7.19 | hackage:0 | array, async, base64-bytestring, blaze-builder, bytestring, case-insensitive, containers, cookie, deepseq, exceptions, filepath, http-types, iproute, mime-types, network, network-uri, random, stm, streaming-commons, text, time, transformers |
| tls | 2.6.4 | hackage:0 | base16-bytestring, bytestring, cereal, crypton, crypton-asn1-encoding, crypton-asn1-types, crypton-x509, crypton-x509-store, crypton-x509-validation, data-default, ech-config, hpke, mtl, network, ram, random, serialise, stm, transformers, unix-time, zlib |
| crypton-connection | 0.4.6 | hackage:4 | bytestring, containers, crypton-socks, crypton-x509-store, crypton-x509-system, data-default, network, tls |
| http-client-tls | 0.4.0 | hackage:0 | base16, bytestring, case-insensitive, containers, cryptohash-md5, crypton-connection, data-default, exceptions, http-client, http-types, network, network-uri, text, tls, transformers |
| aihc-http | 0.1.0.0 | local:tooling/aihc-http | bytestring, http-client, http-client-tls, http-types |
| aihc-hackage-fetch | 0.1.0.0 | local:tooling/aihc-hackage-fetch | aeson, aihc-hackage, aihc-http, bytestring, containers, directory, filepath, tar, time, zlib |
| aihc | 0.3.0 | local:bin/aihc | aeson, aeson-pretty, aihc-cabal-syntax, aihc-cpp, aihc-hackage, aihc-hackage-fetch, aihc-package-plan, aihc-parser, aihc-resolve, aihc-tc, aihc-testing, array, async, binary, brick, bytestring, containers, cryptohash-sha256, deepseq, directory, file-embed, filepath, hedgehog, megaparsec, monoidmap, optparse-applicative, prettyprinter, primitive, process, regex-pcre-builtin, stm, tasty, tasty-hedgehog, tasty-hunit, temporary, terminal-size, text, time, transformers, unix, vector, vty, yaml |
