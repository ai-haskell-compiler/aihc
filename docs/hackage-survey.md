# Hackage survey

This file tells which Hackage packages compile with GHC and with aihc.
`scripts/hackage-survey.sh` adds packages to the two tables below.
On each run, the script takes the most downloaded Hackage packages that are
not in the tables. For each new package, the script compiles the latest
release with `cabal build` and GHC. If GHC compiles it, the script compiles
the same release with `aihc install NAME-VERSION --lint`. Then, the script
runs the test suites of the release with `cabal test`. If they pass with
GHC, the script runs them with `aihc test DIR --lint`. The aihc of these
commands is the aihc of the checkout. The released aihc runs it with
`aihc run exe:aihc`.

The Tests column gives one of these values:

- `pass`: all test suites pass with GHC and with aihc.
- `fail`: all test suites pass with GHC, and a test suite fails with aihc.
- `ghc fail`: a test suite fails with GHC, and aihc does not run them.
- `none`: the package has no test suite.
- `-`: the script did not run the test suites.

Run the script with `nix run .#hackage-survey`. Give the names of packages
as arguments to survey those packages instead of the download list.
The script does not compile a package that is in a table again. To compile
a package again, remove its row. To run only the test suites of the
packages with the Tests value `-`, give the option `--tests-only`. To
compile again the packages that failed with aihc, give the option
`--recheck-failures`.

## Summary

- Packages that compile with GHC: 453
- Packages that compile with aihc: 420
- Packages that do not compile with GHC: 407
- Packages whose test suites pass with aihc: 163
- Packages whose test suites fail with aihc: 85
- Packages whose test suites fail with GHC: 62

## Packages that compile with GHC

| Package | Version | AIHC | Tests | Error |
| ------- | ------- | ---- | ----- | ----- |
| BNFC | 2.9.6.3 | pass | pass |  |
| Cabal | 3.18.2.0 | pass | none |  |
| Cabal-syntax | 3.18.2.0 | pass | none |  |
| Chart | 1.9.5 | pass | none |  |
| Chart-diagrams | 1.9.5.1 | pass | none |  |
| Diff | 2.0.1 | pass | pass |  |
| GLFW-b | 3.3.9.1 | pass | ghc fail |  |
| GLUT | 2.7.0.16 | pass | none |  |
| Glob | 0.10.2 | pass | pass |  |
| HTF | 0.15.0.2 | pass | ghc fail |  |
| HTTP | 4000.5.0 | pass | pass |  |
| HUnit | 1.6.2.0 | pass | pass |  |
| HaTeX | 3.23.0.2 | pass | pass |  |
| HaXml | 1.25.14 | pass | none |  |
| HsOpenSSL | 0.11.7.11 | pass | pass |  |
| IntervalMap | 0.7.0.0 | pass | fail | test/IntervalTests.hs:10:8: error: module ‘Data.IntervalMap.Interval’ not found |
| JuicyPixels | 3.3.10 | pass | fail | timed out after 1800 seconds |
| ListLike | 4.7.8.4 | pass | pass |  |
| MissingH | 1.6.0.3 | pass | pass |  |
| MonadRandom | 0.6.2.1 | pass | none |  |
| OneTuple | 0.4.3 | pass | pass |  |
| QuickCheck | 2.19.0.0 | pass | ghc fail |  |
| SHA | 1.6.4.4 | pass | fail | src/Test.hs:6:8: error: module ‘Data.Digest.Pure.SHA’ not found |
| StateVar | 1.2.2 | pass | none |  |
| Yampa | 0.15.1 | pass | ghc fail |  |
| acid-state | 0.17.0 | pass | pass |  |
| ad | 4.5.6 | pass | ghc fail |  |
| adjunctions | 4.4.4 | pass | pass |  |
| aeson | 2.3.3.0 | pass | pass |  |
| aeson-pretty | 0.8.11 | pass | none |  |
| aivika | 6.2 | pass | none |  |
| alex | 3.5.4.2 | pass | ghc fail |  |
| amqp | 0.24.0 | pass | ghc fail |  |
| ansi-terminal | 1.1.5 | pass | none |  |
| ansi-terminal-game | 1.9.4.0 | pass | pass |  |
| ansi-terminal-types | 1.1.3 | pass | none |  |
| ansi-wl-pprint | 1.1.1 | pass | none |  |
| appar | 0.1.8 | pass | none |  |
| arbtt | 0.12.0.3 | pass | fail | The plan needs build tools that aihc cannot supply: |
| assoc | 1.1.1 | pass | none |  |
| async | 2.2.6 | pass | fail | timed out after 1800 seconds |
| attoparsec | 0.14.4 | pass | pass |  |
| authenticate | 1.3.5.2 | pass | none |  |
| auto-update | 0.2.8 | pass | pass |  |
| aws | 0.25.3 | pass | ghc fail |  |
| base-compat | 0.15.0 | pass | none |  |
| base-compat-batteries | 0.15.0 | pass | pass |  |
| base-orphans | 0.9.4 | pass | fail | test/Data/Version/OrphansSpec.hs:18:21: error: unsolved constraint Data Version |
| base-prelude | 1.6.1.1 | pass | none |  |
| base-unicode-symbols | 0.2.4.2 | pass | none |  |
| base16 | 2.0 | pass | fail | Test suite base16-tests: FAIL (exit code 1) |
| base16-bytestring | 1.0.2.0 | pass | pass |  |
| base64 | 2.1 | pass | pass |  |
| base64-bytestring | 1.2.1.0 | pass | pass |  |
| basement | 0.0.16 | pass | none |  |
| bencoding | 0.4.5.6 | pass | pass |  |
| bifunctors | 5.6.3 | pass | fail | tests/BifunctorSpec.hs:158:13: error: stock Functor deriving does not yet support empty data declarations |
| binary | 0.8.9.3 | pass | ghc fail |  |
| binary-orphans | 1.0.6 | pass | pass |  |
| bitvec | 1.1.6.0 | pass | pass |  |
| blaze-builder | 0.4.4.1 | pass | pass |  |
| blaze-html | 0.9.2.0 | pass | pass |  |
| blaze-markup | 0.8.3.0 | pass | pass |  |
| bloodhound | 1.0.0.0 | pass | ghc fail |  |
| brick | 3.1 | pass | fail | timed out after 1800 seconds |
| bson | 0.4.0.1 | pass | pass |  |
| bv-sized | 1.0.8 | pass | pass |  |
| bytes | 0.17.5 | pass | none |  |
| bytestring | 0.12.2.0 | pass | fail | In filepath-1.4.301.0: The package filepath-1.4.301.0 is installed into the store but depends on the local package bytestring-0.12.2.0. Pass --immutable to inst |
| bytestring-lexing | 0.5.0.16 | pass | pass |  |
| c2hs | 0.28.8 | pass | ghc fail |  |
| cabal-debian | 5.5.1 | pass | - |  |
| cabal-doctest | 1.0.13 | pass | none |  |
| cabal-rpm | 2.3.2 | pass | none |  |
| cabal2nix | 2.21.3 | pass | fail | The plan needs build tools that aihc cannot supply: |
| call-alloy | 0.6.0.3 | pass | ghc fail |  |
| call-stack | 0.4.0 | pass | ghc fail |  |
| case-insensitive | 1.2.2.0 | pass | pass |  |
| cassava | 0.5.4.1 | pass | pass |  |
| cborg | 0.2.10.0 | pass | pass |  |
| cereal | 0.5.8.3 | pass | pass |  |
| cgrep | 9.2.3 | pass | none |  |
| charset | 0.3.12 | pass | none |  |
| chronos | 1.1.7.0 | fail | - | src/Data/Bytes.hs:358:23: error: could not match ByteArrayN t0 with Bytes |
| citeproc | 0.14.2 | pass | pass |  |
| classy-prelude | 1.5.0.3 | pass | pass |  |
| clay | 0.16.1 | fail | - | timed out after 1800 seconds |
| clientsession | 0.9.3.0 | pass | pass |  |
| clock | 0.8.4 | pass | ghc fail |  |
| cmark | 0.6.1 | pass | pass |  |
| cmdargs | 0.10.22 | pass | none |  |
| cndict | 0.10.0 | pass | none |  |
| cobot-io | 0.1.5.8 | fail | - | src/Bio/Chain/Alignment/Scoring.hs:6:5: error: unbound type name ‘BLOSUM62’ |
| colour | 2.3.7 | pass | fail | In ansi-terminal-types-1.1.3: The package ansi-terminal-types-1.1.3 is installed into the store but depends on the local package colour-2.3.7. Pass --immutable |
| combinat | 0.2.10.1 | pass | ghc fail |  |
| commonmark | 0.3.2 | pass | fail | Test suite test-commonmark: FAIL (exit code 1) |
| commonmark-extensions | 0.2.8 | pass | pass |  |
| comonad | 5.0.10 | pass | none |  |
| concurrent-output | 1.10.21 | pass | none |  |
| conduit | 1.3.6.1 | pass | pass |  |
| conduit-combinators | 1.3.0 | pass | none |  |
| conduit-extra | 1.3.8 | pass | pass |  |
| constraints | 0.14.4 | pass | pass |  |
| constraints-extras | 0.4.0.2 | pass | none |  |
| containers | 0.8.1 | pass | none |  |
| contravariant | 1.5.6 | pass | none |  |
| cookie | 0.5.1 | pass | pass |  |
| copilot | 4.8.2 | fail | - | src/What4/Expr/Builder.hs:3360:5: error: could not match IO (Expr t ('BaseArrayType ('::> idx itp) 'BaseRealType)) with IO (Expr t ('BaseArrayType ('::> idx itp |
| copilot-c99 | 4.8.2 | pass | fail | tests/Test/Copilot/Compile/C99.hs:371:1: error: could not match b with a |
| copilot-core | 4.8.2 | pass | pass |  |
| cpphs | 1.20.10 | pass | none |  |
| cql-io | 2.0.0 | pass | - |  |
| criterion | 1.6.5.0 | pass | fail | tests/Properties.hs:9:8: error: ambiguous: module name ‘Prelude.Compat’ |
| crypto-api | 0.13.3 | pass | none |  |
| cryptol | 3.6.0 | fail | - | error: Types.hsc:1:10: fatal error: 'ghc-gmp.h' file not found |
| crypton | 2.3.1 | pass | fail | The plan needs build tools this compiler cannot run: |
| crypton-connection | 0.4.6 | pass | none |  |
| crypton-x509 | 1.11.1 | pass | pass |  |
| crypton-x509-store | 1.10.2 | pass | pass |  |
| crypton-x509-system | 1.10.2 | pass | none |  |
| crypton-x509-validation | 1.11.0 | pass | pass |  |
| cryptonite | 0.30 | pass | fail | Test suite test-cryptonite: FAIL (exit code 1) |
| csound-expression-typed | 0.2.9.0 | pass | none |  |
| data-accessor | 0.2.3.1 | pass | none |  |
| data-default | 0.8.0.2 | pass | pass |  |
| data-default-class | 0.2.0.0 | pass | none |  |
| data-fix | 0.3.4 | pass | none |  |
| dataframe | 3.8.0.0 | fail | - | In dataframe-operations-2.7.0.0: FC generation failed: DataFrame.Operations.Subset: missing given dictionary for ClassPred (TyConInternal "Show" (PackageId {pac |
| debian | 4.1.2 | pass | pass |  |
| deepseq | 1.5.2.0 | pass | pass |  |
| deferred-folds | 0.9.18.10 | pass | pass |  |
| dejafu | 2.4.0.8 | pass | none |  |
| dependent-sum | 0.7.2.0 | pass | none |  |
| deriving-compat | 0.6.8 | pass | fail | In spec (test suite): FC lint failed: |
| dhall | 1.42.3 | pass | ghc fail |  |
| diagrams-contrib | 1.4.8 | pass | pass |  |
| diagrams-core | 1.5.1.2 | pass | none |  |
| diagrams-lib | 1.6.1 | pass | pass |  |
| diagrams-rasterific | 1.5.0.1 | pass | pass |  |
| digest | 0.0.2.1 | pass | none |  |
| digit | 0.15 | pass | ghc fail |  |
| direct-sqlite | 2.3.29 | pass | fail | Test suite test: FAIL (exit code 1) |
| directory | 1.3.11.0 | pass | pass |  |
| discord-haskell | 1.20.0 | pass | none |  |
| distributed-process | 0.7.10 | pass | none |  |
| distributive | 0.6.3 | pass | pass |  |
| dlist | 1.0 | pass | ghc fail |  |
| dns | 4.2.1 | pass | fail | Aihc/Entry.hs:5:19: error: unbound term name ‘main’ |
| dobutokO2 | 0.45.3.0 | fail | - | ListQuantizer.hs:58:14: error: ambiguous: it can name GHC.Internal.Base.foldr or GHC.Internal.Foldable.foldr: term name ‘foldr’ |
| dotenv | 0.12.0.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| double-conversion | 2.0.5.0 | pass | fail | Test suite tests: FAIL (exit code 1) |
| easy-file | 0.2.6 | pass | pass |  |
| either | 5.0.3 | pass | pass |  |
| entropy | 0.4.1.11 | pass | none |  |
| ersatz | 0.6 | pass | ghc fail |  |
| esqueleto | 3.6.0.3 | pass | ghc fail |  |
| exception-transformers | 0.4.0.12 | pass | pass |  |
| exceptions | 0.10.12 | pass | fail | In filepath-1.4.301.0: The package filepath-1.4.301.0 is installed into the store but depends on the local package exceptions-0.10.12. Pass --immutable to insta |
| extra | 1.8.1 | pass | pass |  |
| fast-logger | 3.3.0 | pass | ghc fail |  |
| fb | 2.1.1.2 | fail | - | The plan has packages with known defects: |
| fgl | 5.8.3.1 | pass | pass |  |
| file-embed | 0.0.16.0 | pass | pass |  |
| filepath | 1.5.5.0 | pass | fail | In unix-2.8.8.0: The package unix-2.8.8.0 is installed into the store but depends on the local package filepath-1.5.5.0. Pass --immutable to install both into t |
| fingertree | 0.1.6.3 | pass | fail | tests/ft-properties.hs:7:8: error: module ‘Data.FingerTree’ not found |
| flatparse | 0.5.6.1 | pass | pass |  |
| foldl | 1.4.18 | pass | ghc fail |  |
| force-layout | 0.4.1 | pass | none |  |
| formatting | 7.2.0 | pass | pass |  |
| foundation | 0.0.30 | pass | fail | tests/Test/Foundation/Network/IPv6.hs:27:21: error: unsolved constraint Ord (Word16, Word16, Word16, Word16, Word16, Word16, Word16, Word16) |
| free | 5.2 | pass | none |  |
| free-functors | 1.3 | fail | - | src/Data/Functor/HCofree.hs:95:19: error: unsolved constraint Comonad (HCofree Comonad g) |
| fused-effects | 1.1.2.7 | pass | ghc fail |  |
| generic-deriving | 1.14.7 | pass | fail | In spec (test suite): Template Haskell failed in module ExampleSpec: The compiler does not support the type ListT in a splice result.) |
| generics-sop | 0.5.1.4 | pass | fail | test/Example.hs:240:3: error: unsolved constraint Show (NS I t0) |
| ghc-events | 0.21.0.0 | pass | pass |  |
| ghcid | 1.0.0 | pass | ghc fail |  |
| ginger | 0.10.6.0 | pass | pass |  |
| github | 0.30.0.2 | pass | fail | The plan needs build tools this compiler cannot run: |
| gloss | 1.13.2.2 | pass | none |  |
| gnuplot | 0.5.7 | pass | none |  |
| grammatical-parsers | 0.7.2.1 | fail | - | src/Text/Grampa/Internal/LeftRecursive.hs:194:87: error: unsolved constraint GrammarFunctor (p g s) ~ t0 s |
| graphviz | 2999.20.2.1 | pass | ghc fail |  |
| h-raylib | 6.1.0.0 | pass | none |  |
| haddock-library | 1.11.0 | pass | fail | Aihc/Entry.hs:5:19: error: unbound term name ‘main’ |
| hakyll | 4.17.0.0 | pass | pass |  |
| half | 0.3.3 | pass | pass |  |
| hamlet | 1.2.0 | pass | none |  |
| happstack-server | 7.9.5 | pass | pass |  |
| happy | 2.2 | pass | ghc fail |  |
| happy-lib | 2.2 | pass | none |  |
| hashable | 1.5.1.0 | pass | pass |  |
| hashtables | 1.4.2 | pass | pass |  |
| haskeline | 0.8.5.0 | pass | ghc fail |  |
| haskell-lexer | 1.2.1 | pass | none |  |
| haskell-src-exts | 1.24.0 | pass | pass |  |
| haskell-src-meta | 0.8.16 | pass | pass |  |
| haskoin-core | 3.0.1 | pass | fail | test/Haskoin/Transaction/JudgeSpec.hs:112:1: error: could not match TxOut with SigInput |
| haskoin-store-data | 4.0.0 | pass | - |  |
| hasql | 2.2.0.0 | pass | ghc fail |  |
| hasql-pool | 1.7.0.0 | pass | ghc fail |  |
| hasql-transaction | 1.2.3.3 | pass | ghc fail |  |
| hedgehog | 1.7 | pass | pass |  |
| hedis | 0.16.4 | pass | ghc fail |  |
| hjsmin | 0.2.1 | pass | ghc fail |  |
| hkgr | 0.5.1 | pass | none |  |
| hledger | 2.0 | pass | pass |  |
| hledger-ui | 2.0 | pass | - |  |
| hledger-web | 2.0 | fail | - | In hledger-web-2.0: Template Haskell failed in module Hledger.Web.App: The compiler does not support the pattern ViewP in a splice result.) |
| hmatrix | 0.20.2 | pass | none |  |
| hoauth2 | 2.15.2 | fail | - | The plan has packages with known defects: |
| hpack | 0.39.6 | pass | pass |  |
| hsc2hs | 0.68.10 | pass | pass |  |
| hslogger | 1.3.2.0 | pass | pass |  |
| hslua | 2.5.0 | pass | pass |  |
| hspec | 2.11.18 | pass | none |  |
| hspec-core | 2.11.18 | pass | fail | Test suite spec: FAIL (exit code -6) |
| hspec-discover | 2.11.18 | pass | fail | The plan needs build tools this compiler cannot run: |
| hspec-expectations | 0.8.4 | pass | pass |  |
| hspec-meta | 2.11.18 | pass | none |  |
| http-api-data | 0.7 | pass | fail | The plan needs build tools this compiler cannot run: |
| http-client | 0.7.19 | pass | fail | The plan needs build tools this compiler cannot run: |
| http-client-tls | 0.4.0 | pass | pass |  |
| http-conduit | 2.3.9.1 | pass | ghc fail |  |
| http-date | 0.0.13 | pass | pass |  |
| http-media | 0.8.1.1 | pass | pass |  |
| http-types | 0.12.6 | pass | ghc fail |  |
| http2 | 5.4.14 | pass | fail | The plan needs build tools this compiler cannot run: |
| http3 | 0.1.12 | pass | pass |  |
| hvega | 0.12.0.7 | pass | pass |  |
| hw-prim | 0.6.3.2 | pass | ghc fail |  |
| hxt | 9.3.1.22 | pass | none |  |
| hyphenation | 0.8.3 | pass | none |  |
| indexed-traversable | 0.1.5 | pass | none |  |
| indexed-traversable-instances | 0.1.2.1 | pass | pass |  |
| insert-ordered-containers | 0.4 | pass | fail | Test suite ins-ord-containers-tests: FAIL (exit code 1) |
| integer-logarithms | 1.0.5 | pass | pass |  |
| invariant | 0.6.5 | pass | pass |  |
| io-streams | 1.5.2.2 | pass | pass |  |
| iproute | 1.8.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| kan-extensions | 5.2.8 | pass | none |  |
| katip | 0.8.8.4 | pass | pass |  |
| keiro-dsl | 0.27.0.0 | fail | - | src/Effectful/Labeled/Error.hs:92:23: error: unsolved constraint :> (Labeled t0 (Error e)) es |
| keter | 2.5.0 | pass | pass |  |
| language-c-quote | 0.13.0.2 | pass | pass |  |
| language-docker | 16.0.1 | pass | pass |  |
| lens | 5.3.6 | pass | fail | tests/templates.hs:324:12: error: could not match b with b' |
| libarchive | 3.0.6.0 | fail | - | src/Codec/Archive/Foreign/Archive/Macros.chs:44:8: error: module ‘Codec.Archive.Types’ not found |
| lifted-async | 0.11.0 | pass | pass |  |
| lifted-base | 0.2.3.12 | pass | ghc fail |  |
| linear | 1.23.3 | pass | pass |  |
| liquid-fixpoint | 0.9.6.3.8 | fail | - | src/Language/REST/SMT.hs:55:24: error: not exported: term name ‘dataToTag#’ |
| logict | 0.8.2.0 | pass | pass |  |
| lsp | 2.8.0.0 | fail | - | In lsp-types-2.4.0.0: Template Haskell failed in module Language.LSP.Protocol.Types.Lens: splice 0 (after reify of ImplementationParams, Maybe, ProgressToken, M |
| lsp-test | 0.18.0.0 | pass | ghc fail |  |
| lsp-types | 2.4.0.0 | fail | - | In lsp-types-2.4.0.0: Template Haskell failed in module Language.LSP.Protocol.Types.Lens: splice 0 (after reify of ImplementationParams, Maybe, ProgressToken, M |
| lucid | 2.11.20260427 | pass | pass |  |
| math-functions | 0.3.4.4 | pass | fail | Test suite math-function-tests: FAIL (exit code 1) |
| megaparsec | 9.8.3 | pass | none |  |
| memory | 0.18.0 | pass | pass |  |
| microlens | 0.5.0.0 | pass | none |  |
| microlens-mtl | 0.2.1.1 | pass | none |  |
| microlens-platform | 0.4.4.2 | pass | none |  |
| microlens-th | 0.4.3.18 | pass | pass |  |
| mighttpd2 | 4.0.12 | fail | - | The plan has packages with known defects: |
| mime-types | 0.1.2.2 | pass | none |  |
| mmorph | 1.2.2 | pass | none |  |
| monad-control | 1.0.3.1 | pass | none |  |
| monad-logger | 0.3.42 | pass | none |  |
| mongoDB | 2.7.1.4 | fail | - | The plan has packages with known defects: |
| mono-traversable | 1.0.21.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| monoid-subclasses | 1.2.6.1 | pass | pass |  |
| msgpack | 1.0.1.0 | pass | pass |  |
| mtl | 2.3.2 | pass | none |  |
| mustache | 2.4.3.1 | pass | pass |  |
| mwc-random | 0.15.3.0 | pass | ghc fail |  |
| neat-interpolation | 0.5.1.4 | pass | pass |  |
| network | 3.2.16.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| network-byte-order | 0.1.10 | pass | none |  |
| network-uri | 2.6.4.2 | pass | pass |  |
| ngx-export | 1.7.11.1 | pass | none |  |
| old-time | 1.1.1.0 | pass | fail | clang: error: linker command failed with exit code 1 (use -v to see invocation) |
| opaleye | 0.10.8.0 | pass | ghc fail |  |
| optparse-applicative | 0.19.0.0 | pass | fail | tests/Examples/Cabal.hs:44:17: error: unhandled syntax: term name ‘EProc’ |
| optparse-generic | 1.5.3 | pass | none |  |
| os-string | 2.0.11 | pass | fail | timed out after 1800 seconds |
| pandoc | 3.14 | pass | ghc fail |  |
| pandoc-crossref | 0.3.26 | fail | - | lib-internal/Text/Pandoc/CrossRef/Util/Generic.hs:98:1: error: could not match [t0] → WS [t0] with b |
| pandoc-plot | 1.9.2 | fail | - | In pandoc-types-1.23.1.2: Template Haskell failed in module Text.Pandoc.Definition: splice 0 (after reify of MetaValue, MetaValue, Map, Text, MetaValue, Map, Me |
| pandoc-types | 1.23.1.2 | pass | fail | clang: error: linker command failed with exit code 1 (use -v to see invocation) |
| parallel | 3.3.0.0 | pass | none |  |
| parsec | 3.1.18.0 | pass | fail | Test suite parsec-issue171: FAIL (exit code 1) |
| parser-combinators | 1.4.0 | pass | pass |  |
| parsers | 0.12.12 | pass | pass |  |
| patat | 0.15.2.0 | fail | - | In pandoc-types-1.23.1.2: Template Haskell failed in module Text.Pandoc.Definition: splice 0 (after reify of MetaValue, MetaValue, Map, Text, MetaValue, Map, Me |
| persistent | 2.18.1.0 | pass | pass |  |
| persistent-mongoDB | 2.13.1.0 | fail | - | The plan has packages with known defects: |
| persistent-postgresql | 2.14.3.0 | pass | ghc fail |  |
| persistent-sqlite | 2.13.3.1 | pass | fail | src/Init.hs:87:8: error: module ‘Control.Monad.Logger’ not found |
| persistent-template | 2.12.0.0 | pass | none |  |
| phino | 0.0.173 | pass | ghc fail |  |
| pointed | 5.0.5 | pass | none |  |
| pontarius-xmpp | 0.5.7.2 | fail | - | The plan has packages with known defects: |
| postgresql-binary | 0.15.0.1 | pass | ghc fail |  |
| postgresql-libpq | 0.11.0.0 | pass | pass |  |
| postgresql-simple | 0.7.0.1 | pass | ghc fail |  |
| pretty-show | 1.10 | pass | none |  |
| pretty-simple | 4.1.4.0 | pass | none |  |
| prettyprinter | 1.7.2 | pass | ghc fail |  |
| prettyprinter-ansi-terminal | 1.1.4 | pass | ghc fail |  |
| primitive | 0.9.1.0 | pass | pass |  |
| primitive-extras | 0.10.2.2 | pass | pass |  |
| process | 1.6.30.0 | pass | none |  |
| profunctors | 5.6.3 | pass | none |  |
| propellor | 5.18 | fail | - | src/Propellor/Property.hs:302:1: error: unsolved constraint t0 MetaType ~ DemoteRep 'KProxy |
| protolude | 0.3.5 | pass | none |  |
| psqueues | 0.2.8.3 | pass | pass |  |
| pusher-http-haskell | 2.1.0.28 | fail | - | The plan has packages with known defects: |
| quic | 0.3.27 | pass | pass |  |
| quickcheck-instances | 0.4 | pass | pass |  |
| random | 1.3.1 | pass | fail | test/Spec.hs:285:45: error: unsolved constraint StatefulGen g m |
| ratel | 2.0.0.19 | pass | pass |  |
| rattletrap | 14.1.4 | pass | ghc fail |  |
| reactive-banana | 1.3.2.0 | pass | fail | Test suite unit: FAIL (exit code 1) |
| rebase | 1.23 | pass | none |  |
| recursion-schemes | 5.2.3 | pass | pass |  |
| reducers | 3.12.5 | pass | none |  |
| reflection | 2.1.9 | pass | fail | Test suite spec: FAIL (exit code -11) |
| regex-base | 0.94.0.3 | pass | none |  |
| regex-posix | 0.96.0.2 | pass | none |  |
| regex-tdfa | 1.3.2.7 | pass | fail | Could not resolve dependencies. The plan needs packages that aihc cannot build: |
| relational-query | 0.12.3.1 | pass | pass |  |
| resourcet | 1.3.0 | pass | pass |  |
| retry | 0.9.3.1 | pass | pass |  |
| safe | 0.3.21 | pass | pass |  |
| safe-exceptions | 0.1.7.4 | pass | ghc fail |  |
| sbp | 6.5.2 | pass | pass |  |
| sbv | 14.9 | pass | ghc fail |  |
| scientific | 0.3.10.0 | pass | fail | Test suite test-scientific: FAIL (exit code 1) |
| semialign | 1.4 | pass | none |  |
| semigroupoids | 6.0.2 | pass | none |  |
| semigroups | 0.20.1 | pass | none |  |
| servant | 0.20.3.0 | pass | fail | test/Servant/LinksSpec.hs:133:9: error: unsolved constraint Or (IsElem' (:> "hi" (:> (Capture' '[] "name" [Char]) (:> (QueryParam' (': Required '[]) "capital" B |
| servant-auth-server | 0.4.10.0 | fail | - | In servant-auth-server-0.4.10.0: FC lint failed: |
| servant-blaze | 0.9.1 | pass | pass |  |
| servant-client | 0.20.3.0 | pass | fail | README.lhs:1:1: error: unexpected # |
| servant-client-core | 0.20.3.0 | pass | pass |  |
| servant-docs | 0.13.1 | pass | fail | test/Servant/DocsSpec.hs:82:15: error: unsolved constraint Or (IsIn (:> (ReqBody' (': Required (': Strict '[])) (': JSON '[]) [Char]) (Verb 'POST 200 (': JSON ' |
| servant-lucid | 0.9.0.6 | pass | pass |  |
| servant-server | 0.20.3.0 | pass | fail | test/Servant/Server/Internal/ContextSpec.hs:28:15: error: unsolved constraint HasContextEntry (': Char '[]) Bool |
| servant-swagger | 1.2.3 | pass | ghc fail |  |
| shake | 0.19.9 | pass | ghc fail |  |
| shakespeare | 2.2.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| shelly | 1.12.1.1 | pass | fail | test/src/LiftedSpec.hs:20:32: error: unsolved constraint ToFilePath t0 |
| simple-sendfile | 0.2.34 | pass | fail | timed out after 1800 seconds |
| singletons | 3.0.4 | pass | fail | tests/ByHand2.hs:240:1: error: kind mismatch: expected a, got Type |
| skylighting | 0.15.0.1 | pass | none |  |
| skylighting-core | 0.15.0.1 | pass | pass |  |
| snap | 1.1.3.3 | fail | - | The plan has packages with known defects: |
| snap-core | 1.0.5.1 | pass | pass |  |
| snap-server | 1.1.2.1 | pass | fail | Test suite testsuite: FAIL (exit code -13) |
| some | 1.1 | pass | pass |  |
| split | 0.2.5.1 | pass | pass |  |
| splitmix | 0.1.3.2 | pass | pass |  |
| sqlite-simple | 0.4.19.0 | pass | fail | Test suite test: FAIL (exit code 1) |
| statistics | 0.16.5.0 | pass | ghc fail |  |
| stm | 2.5.3.1 | pass | none |  |
| stm-containers | 1.2.2 | pass | pass |  |
| stratosphere | 1.0.1 | pass | ghc fail |  |
| streaming | 0.2.4.0 | pass | pass |  |
| streaming-bytestring | 0.3.4 | pass | pass |  |
| streaming-commons | 0.2.3.1 | pass | pass |  |
| streamly | 0.11.1 | pass | none |  |
| strict | 0.5.1 | pass | none |  |
| swagger2 | 2.9.2 | pass | ghc fail |  |
| swish | 0.10.11.0 | pass | fail | Test suite test-builtinmap: FAIL (exit code 1) |
| syb | 0.7.4 | pass | pass |  |
| syntactic | 3.8.5 | fail | - | src/Language/Syntactic/Sugar.hs:137:12: error: unsolved constraint SyntacticN f (SmartFun t0 sig) |
| system-filepath | 0.4.14.1 | pass | fail | Test suite filesystem_path_tests: FAIL (exit code 1) |
| tagged | 0.9 | pass | none |  |
| tar | 0.7.2.0 | pass | fail | In properties (test suite): FC lint failed: |
| tasty | 1.5.5 | pass | none |  |
| tasty-golden | 2.3.6 | pass | pass |  |
| tasty-hunit | 0.10.2 | pass | none |  |
| tasty-quickcheck | 0.11.1 | pass | pass |  |
| temporary | 1.3 | pass | pass |  |
| texmath | 0.13.3.5 | pass | fail | Data/Aeson/Types/Internal.hs:130:5: error: not a method of the class Monad: term name ‘fail’ |
| text | 2.1.5 | pass | ghc fail |  |
| text-builder | 1.0.0.6 | pass | pass |  |
| text-icu | 0.8.0.5 | pass | ghc fail |  |
| text-iso8601 | 0.2.0.0 | pass | pass |  |
| text-short | 0.1.6.1 | pass | fail | timed out after 1800 seconds |
| text-show | 3.11.4 | fail | - | In text-show-3.11.4: Template Haskell failed in module TextShow.GHC.Event: The splice cannot use the package ghc-internal of FdKey.) |
| th-abstraction | 0.7.2.0 | pass | fail | In unit-tests (test suite): FC generation failed: Types: unbound runtime-representation variable: rep314350 |
| th-compat | 0.1.7 | pass | fail | The plan needs build tools this compiler cannot run: |
| th-expand-syns | 0.4.12.0 | pass | pass |  |
| th-lift | 0.8.7 | pass | fail | In test (test suite): FC lint failed: |
| th-lift-instances | 0.1.20 | pass | pass |  |
| th-orphans | 0.13.17 | pass | fail | In test (test suite): Template Haskell failed in module Main: In aihc-splice-test-0: Template Haskell failed in module AihcSplice: splice 0: the engine failed: |
| these | 1.2.1 | pass | none |  |
| tidal | 1.10.3 | pass | pass |  |
| time | 1.16.0.1 | pass | fail | In unix-2.8.8.0: The package unix-2.8.8.0 is installed into the store but depends on the local package time-1.16.0.1. Pass --immutable to install both into the |
| time-compat | 1.9.9 | pass | pass |  |
| time-manager | 0.5.2 | pass | pass |  |
| tls | 2.6.5 | pass | fail | The plan needs build tools this compiler cannot run: |
| toysolver | 0.10.0 | pass | fail | aihc runtime: collector reached an invalid address |
| transformers | 0.6.3.0 | pass | none |  |
| transformers-base | 0.4.6.1 | pass | none |  |
| transformers-compat | 0.8 | pass | none |  |
| trifecta | 2.1.4 | pass | pass |  |
| turtle | 1.6.2 | pass | ghc fail |  |
| typed-process | 0.2.13.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| typst | 0.12.1 | pass | fail | Test suite typst-test: FAIL (exit code -6) |
| unicode-collation | 0.1.3.7 | pass | pass |  |
| unix | 2.8.8.0 | pass | ghc fail |  |
| unix-compat | 0.7.4.1 | pass | pass |  |
| unix-time | 0.6.0 | pass | fail | The plan needs build tools this compiler cannot run: |
| unliftio | 0.2.25.1 | pass | ghc fail |  |
| unliftio-core | 0.2.1.0 | pass | none |  |
| unordered-containers | 0.2.21.1 | pass | fail | 0 of 1 test suite passed. |
| utf8-string | 1.0.2 | pass | pass |  |
| uuagc | 0.9.57 | pass | none |  |
| uuid | 1.3.16.1 | pass | pass |  |
| uuid-types | 1.0.6.1 | pass | pass |  |
| vault | 0.3.2.0 | pass | pass |  |
| vector | 0.13.2.0 | pass | ghc fail |  |
| vector-algorithms | 0.9.1.1 | pass | fail | timed out after 1800 seconds |
| vector-binary-instances | 0.2.5.2 | pass | pass |  |
| versions | 6.0.9 | pass | pass |  |
| void | 0.7.4 | pass | none |  |
| vty | 6.7 | pass | none |  |
| wai | 3.2.5 | pass | pass |  |
| wai-app-file-cgi | 3.3.0 | fail | - | The plan has packages with known defects: |
| wai-app-static | 3.2.1 | pass | pass |  |
| wai-extra | 3.1.18 | pass | fail | The plan needs build tools this compiler cannot run: |
| wai-logger | 2.5.1 | pass | pass |  |
| warp | 3.4.22 | pass | fail | The plan needs build tools this compiler cannot run: |
| warp-tls | 3.4.19 | pass | pass |  |
| web-routes | 0.27.17 | pass | pass |  |
| webauthn | 0.12.0.0 | fail | - | src/Crypto/WebAuthn/AttestationStatementFormat/None.hs:26:1: error: unsolved constraint Exception (AttStmtVerificationError Format) |
| websockets | 0.13.0.0 | pass | pass |  |
| witch | 1.4.0.1 | pass | fail | Test suite witch-test-suite: FAIL (exit code 1) |
| witherable | 0.5 | pass | pass |  |
| word8 | 0.1.4 | pass | pass |  |
| x509 | 1.7.7 | pass | pass |  |
| xcffib | 1.14.0 | pass | pass |  |
| xml-conduit | 1.10.1.0 | pass | ghc fail |  |
| xmlhtml | 0.2.5.4 | pass | fail | Test suite testsuite: FAIL (exit code -6) |
| yaml | 0.11.11.2 | pass | ghc fail |  |
| yesod-auth-oauth2 | 0.8.0.0 | fail | - | The plan has packages with known defects: |
| yesod-test | 1.7.0.3 | pass | fail | In test (test suite): Template Haskell failed in module Main: The compiler does not support the pattern ViewP in a splice result.) |
| zip-archive | 0.5 | pass | pass |  |
| zlib | 0.7.1.1 | pass | pass |  |

## Packages that do not compile with GHC

| Package | Version | Error |
| ------- | ------- | ----- |
| Agda | 2.8.0.2 | src/Data/Set/NonEmpty/Internal.hs:471:37: error: [GHC-83865] • Couldn't match type: Set a |
| Allure | 0.11.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package SDL2_ttf>=2.0.12, not found in the pkg-config database) |
| AspectAG | 0.8.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: AspectAG => base>=4.20.0.0 && <4.21) |
| BlogLiterately | 0.8.8.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: BlogLiterately => base>=4.0 && <4.18) |
| BlogLiterately-diagrams | 0.3.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: BlogLiterately-diagrams => base>=4.3 && <4.18) |
| DRBG | 0.5.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: cipher-aes128 => cipher-aes128:setup.Cabal>=1.10 && <3.7) |
| DSH | 0.12.0.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: kure => dlist>=0.6 && <1) |
| Frames | 0.7.4.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: Frames => base>=4.10 && <4.20) |
| GPipe | 2.2.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: GPipe => transformers>=0.5.2 && <0.6) |
| Gifcurry | 3.0.0.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: Gifcurry => base>=4.9 && <4.10) |
| HDBC-postgresql | 2.5.0.2 | Error: [Cabal-6666] The program 'pgconfig or pg_config' is required but it could not be found. |
| HaRe | 0.8.4.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: HaRe => base>=4.8.1.0 && <4.10) |
| LambdaHack | 0.11.0.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package SDL2_ttf>=2.0.12, not found in the pkg-config database) |
| MFlow | 0.4.6.0 | Control/Monad/Loc/Transformers.hs:11:1: error: [GHC-61948] Could not find module ‘Control.Monad.Trans.Error’. |
| MonadCatchIO-transformers | 0.3.1.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: MonadCatchIO-transformers => base<4.9) |
| Plot-ho-matic | 0.12.2.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk+-3.0-any, not found in the pkg-config database) |
| Spock | 0.14.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: exceptions => mtl==2.3.2/installed-803d, Spock-core => mtl>=2.1 && <2.3) |
| TypeCompose | 0.9.14 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: TypeCompose => base>=4.9 && <4.16) |
| VKHS | 1.9.2 | Hidden/RegexPRCore.hs:34:70: error: [GHC-61689] Module ‘Control.Monad.State’ does not export ‘liftM’. |
| Villefort | 0.1.2.19 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: Villefort => time>=1.6.0 && <1.7) |
| VulkanMemoryAllocator | 0.11.1.0 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| Win32 | 2.14.2.2 | Error: [Cabal-7127] Cannot build the package Win32-2.14.2.2 because none of the components are available to build: the library is marked as 'buildable: False' |
| Workflow | 0.8.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: Workflow => base>=4 && <4.12) |
| X11 | 1.10.3 | configure: error: in `/privatesources/X11-1.10.3/dist-newstyle/build/aarch64-osx/ghc-9.12.4/X11-1.10.3/build': |
| Z-Data | 2.0.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: Z-Data => deepseq^>=1.4, pretty => deepseq==1.5.1.0/installed-e519) |
| Z-IO | 2.0.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: Z-IO => primitive>=0.7.3 && <0.8) |
| aeson-injector | 2.0.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: aeson-injector => base>=4.7 && <4.17) |
| alg | 0.2.13.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: alg => base>=4.11 && <4.15) |
| amazonka | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka => base>=4.12 && <4.19) |
| amazonka-autoscaling | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-autoscaling => base>=4.12 && <4.19) |
| amazonka-cloudformation | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudformation => base>=4.12 && <4.19) |
| amazonka-cloudfront | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudfront => base>=4.12 && <4.19) |
| amazonka-cloudhsm | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudhsm => base>=4.12 && <4.19) |
| amazonka-cloudsearch | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudsearch => base>=4.12 && <4.19) |
| amazonka-cloudsearch-domains | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudsearch-domains => base>=4.12 && <4.19) |
| amazonka-cloudtrail | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudtrail => base>=4.12 && <4.19) |
| amazonka-cloudwatch | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudwatch => base>=4.12 && <4.19) |
| amazonka-cloudwatch-logs | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cloudwatch-logs => base>=4.12 && <4.19) |
| amazonka-codecommit | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-codecommit => base>=4.12 && <4.19) |
| amazonka-codedeploy | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-codedeploy => base>=4.12 && <4.19) |
| amazonka-codepipeline | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-codepipeline => base>=4.12 && <4.19) |
| amazonka-cognito-identity | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cognito-identity => base>=4.12 && <4.19) |
| amazonka-cognito-sync | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-cognito-sync => base>=4.12 && <4.19) |
| amazonka-config | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-config => base>=4.12 && <4.19) |
| amazonka-core | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-core => base>=4.12 && <4.19) |
| amazonka-datapipeline | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-datapipeline => base>=4.12 && <4.19) |
| amazonka-devicefarm | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-devicefarm => base>=4.12 && <4.19) |
| amazonka-directconnect | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-directconnect => base>=4.12 && <4.19) |
| amazonka-dynamodb | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-dynamodb => base>=4.12 && <4.19) |
| amazonka-ec2 | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-ec2 => base>=4.12 && <4.19) |
| amazonka-ecs | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-ecs => base>=4.12 && <4.19) |
| amazonka-efs | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-efs => base>=4.12 && <4.19) |
| amazonka-elasticache | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-elasticache => base>=4.12 && <4.19) |
| amazonka-elasticbeanstalk | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-elasticbeanstalk => base>=4.12 && <4.19) |
| amazonka-elastictranscoder | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-elastictranscoder => base>=4.12 && <4.19) |
| amazonka-elb | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-elb => base>=4.12 && <4.19) |
| amazonka-emr | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-emr => base>=4.12 && <4.19) |
| amazonka-glacier | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-glacier => base>=4.12 && <4.19) |
| amazonka-iam | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-iam => base>=4.12 && <4.19) |
| amazonka-importexport | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-importexport => base>=4.12 && <4.19) |
| amazonka-iot | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-iot => base>=4.12 && <4.19) |
| amazonka-kinesis | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-kinesis => base>=4.12 && <4.19) |
| amazonka-kms | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-kms => base>=4.12 && <4.19) |
| amazonka-lambda | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-lambda => base>=4.12 && <4.19) |
| amazonka-marketplace-analytics | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-marketplace-analytics => base>=4.12 && <4.19) |
| amazonka-ml | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-ml => base>=4.12 && <4.19) |
| amazonka-opsworks | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-opsworks => base>=4.12 && <4.19) |
| amazonka-rds | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-rds => base>=4.12 && <4.19) |
| amazonka-redshift | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-redshift => base>=4.12 && <4.19) |
| amazonka-route53 | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-route53 => base>=4.12 && <4.19) |
| amazonka-route53-domains | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-route53-domains => base>=4.12 && <4.19) |
| amazonka-s3 | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-s3 => base>=4.12 && <4.19) |
| amazonka-sdb | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-sdb => base>=4.12 && <4.19) |
| amazonka-ses | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-ses => base>=4.12 && <4.19) |
| amazonka-sns | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-sns => base>=4.12 && <4.19) |
| amazonka-sqs | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-sqs => base>=4.12 && <4.19) |
| amazonka-ssm | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-ssm => base>=4.12 && <4.19) |
| amazonka-storagegateway | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-storagegateway => base>=4.12 && <4.19) |
| amazonka-sts | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-sts => base>=4.12 && <4.19) |
| amazonka-support | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-support => base>=4.12 && <4.19) |
| amazonka-swf | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-swf => base>=4.12 && <4.19) |
| amazonka-workspaces | 2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: amazonka-workspaces => base>=4.12 && <4.19) |
| amqp-utils | 0.6.9.0 | cbits/runProcess.c:252:13: error: error: call to undeclared function 'execvpe'; ISO C99 and later do not support implicit function declarations [-Wimplicit-func |
| antiope-athena | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-core => base>=4.12 && <4.19) |
| antiope-contract | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-s3 => base>=4.12 && <4.19) |
| antiope-core | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-core => base>=4.12 && <4.19) |
| antiope-dynamodb | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-dynamodb => base>=4.12 && <4.19) |
| antiope-messages | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-core => base>=4.12 && <4.19) |
| antiope-optparse-applicative | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-s3 => base>=4.12 && <4.19) |
| antiope-s3 | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-s3 => base>=4.12 && <4.19) |
| antiope-sns | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-sns => base>=4.12 && <4.19) |
| antiope-sqs | 7.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-sqs => base>=4.12 && <4.19) |
| apiary | 2.1.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: apiary => wai-extra>=3.0.15 && <3.1) |
| ascii | 1.7.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: ascii => base^>=4.16 \|\| ^>=4.17 \|\| ^>=4.18 \|\| ^>=4.19) |
| asn1-data | 0.7.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: asn1-data => base>=3 && <4.13) |
| ats-format | 0.2.0.36 | src/Language/ATS/Lexer.x:554:10: error: [GHC-59692] Duplicate instance declarations: |
| ats-pkg | 3.5.0.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhall => aeson>=1.0.0.0 && <2.3) |
| aura | 3.2.10 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: aura => http-client-tls^>=0.3) |
| avro | 0.6.2.1 | src/Data/Avro/Internal/Time.hs:10:1: error: [GHC-87110] Could not load module ‘Data.Time.Format.Internal’. |
| aws-sdk | 0.12.4 | Text/Config/TH.hs:48:5: error: [GHC-83865] • Couldn't match type: [m0 DerivClause] -> m0 Dec |
| b9 | 3.2.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: b9 => lens>=4 && <5) |
| bamboo | 2010.2.25 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haskell98 => base>=4.7 && <4.8, array => base==4.21.2.0/installed-4943) |
| binary-strict | 0.4.8.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: binary-strict => base>=4.12 && <4.15) |
| bioinformatics-toolkit | 0.10.0 | In file included from htslib-1.9/bcf_sr_sort.c:25:0: error: htslib-1.9/config.h:17:1: error: |
| birch-beer | 0.4.2.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: typed-spreadsheet => text<1.3) |
| bishbosh | 0.1.4.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: bishbosh => deepseq^>=1.4.1, bytestring => deepseq==1.5.1.0/installed-e519) |
| blockfrost-client | 0.13.0.0 | src/Blockfrost/Types/Shared/ValidationPurpose.hs:15:20: error: [GHC-76037] Not in scope: type constructor or class ‘ConstructorTagModifier’ |
| boomerang | 1.4.9.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: boomerang => template-haskell<2.23) |
| buildbox | 2.2.1.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: buildbox => base>=4.4 && <4.13) |
| cabal-cache | 1.2.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: effectful-zoo => base>=4.17.2.1 && <4.20) |
| cabal-helper | 1.1.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: cabal-helper => template-haskell<2.17 && >=2.11.1.0) |
| cabal-install | 3.18.2.0 | configure: error: required <resolv.h> header not found |
| cabal2arch | 1.1 | Distribution/ArchLinux/PkgBuild.hs:176:10: error: [GHC-76037] Not in scope: type constructor or class ‘Text’ |
| cachix | 1.14.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package nix-store-any, not found in the pkg-config database) |
| cairo | 0.13.12.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package cairo>=1.2.0, not found in the pkg-config database) |
| calamity | 0.12.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: calamity => typerep-map>=0.5 && <0.7) |
| call | 0.1.4.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: call => vector>=0.9 && <0.13) |
| candid | 0.5.0.3 | src/Codec/Candid/Types.hs:176:22: error: [GHC-87543] Ambiguous occurrence ‘prettyAnn’. |
| casadi-bindings | 3.4.5.0 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| certificate | 1.3.9 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: certificate => base>=3 && <4.8) |
| chatter | 0.9.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: regex-tdfa-text => regex-base<0.94) |
| chp | 2.2.0.1 | Control/Concurrent/CHP/Poison.hs:41:10: error: [GHC-39999] • No instance for ‘Applicative WithPoison’ |
| cipher-aes128 | 0.7.0.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: cipher-aes128 => cipher-aes128:setup.Cabal>=1.10 && <3.7) |
| clafer | 0.4.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: json-builder => base>=4 && <4.11) |
| clash-ghc | 1.10.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: clash-ghc => ghci>=9.6.0 && <9.15) |
| clash-lib | 1.10.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: clash-lib => ghci>=9.6.0 && <9.15) |
| clash-prelude | 1.10.3 | Error: [Cabal-7107] Could not resolve dependencies: |
| clash-vhdl | 0.7.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: clash-vhdl => wl-pprint-text>=1.1.0.0 && <1.2) |
| classy-prelude-yesod | 1.5.0 | Yesod/Static.hs:414:22: error: [GHC-39999] • Could not deduce ‘ByteArray.ByteArrayAccess (Digest MD5)’ |
| clckwrks | 0.28.0.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: userid => base>=4.6 && <4.21) |
| clckwrks-plugin-page | 0.4.3.26 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: clckwrks-plugin-page => base>=4.3 && <4.17) |
| codex | 0.6.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: codex => zlib>=0.5.4.1 && <0.7) |
| compdata | 0.13.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: compdata => base>=4.16 && <4.20) |
| composite-base | 0.8.3.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: composite-base => template-haskell>=2.11.1.0 && <2.22) |
| composite-ekg | 0.8.2.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: composite-ekg => text>=1.2.2.2 && <1.3) |
| concraft | 0.14.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: concraft => zlib>=0.5 && <0.7) |
| configuration-tools | 0.7.1 | src/Configuration/Utils/Setup.hs:199:37: error: [GHC-83865] • Couldn't match expected type ‘Distribution.Verbosity.Verbosity’ |
| control-monad-exception | 0.11.4 | Control/Monad/Loc/Transformers.hs:11:1: error: [GHC-61948] Could not find module ‘Control.Monad.Trans.Error’. |
| couchdb-conduit | 0.10.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: couchdb-conduit => transformers>=0.2 && <0.4) |
| cpsa | 4.4.9 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: cpsa => deepseq>=1.4.8 && <1.5, bytestring => deepseq==1.5.1.0/installed-e519) |
| crackNum | 4.8 | Error: [Cabal-7107] Could not resolve dependencies: |
| creatur | 5.9.30 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: creatur => unix^>=2.7.2) |
| cryptocipher | 0.6.2 | Crypto/Cipher/Blowfish/Primitive.hs:47:36: error: [GHC-39999] • No instance for ‘MonadFail (Either String)’ |
| cuda | 0.13.0.0 | Error: setup: |
| darcs | 2.18.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: darcs => base>=4.10 && <4.20) |
| darcs-beta | 2.7.99.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: darcs-beta => darcs-beta:setup.Cabal>=1.7 && <1.25) |
| data-lens | 2.11.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: data-lens => containers>=0.3 && <0.6) |
| data-lens-template | 2.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: data-lens-template => template-haskell>=2.11 && <2.12) |
| dataenc | 0.14.0.7 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dataenc => base>=3.0.0 && <4.8) |
| derive | 2.6.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: derive => haskell-src-exts>=1.20 && <1.21) |
| dhall-json | 1.7.12 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhall-json => aeson>=1.4.6.0 && <2.2) |
| dhall-lsp-server | 1.1.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhall-lsp-server => aeson>=1.3.1.1 && <2.3) |
| dhall-nix | 1.1.27 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hnix => template-haskell>=2.13 && <2.22) |
| dhall-text | 1.0.18 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhall-text => text>=0.11.1.0 && <1.3) |
| dhscanner-ast | 1.6.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhscanner-ast => base>=4.22 && <4.23) |
| dhscanner-bitcode | 2.4.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhscanner-bitcode => base>=4.22 && <4.23) |
| dhscanner-kbgen | 2.4.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: dhscanner-kbgen => base>=4.22 && <4.23) |
| diagrams-builder | 0.8.0.6 | Error: [Cabal-7107] Could not resolve dependencies: |
| diagrams-cairo | 1.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package pango>=0 && <1.26.0 \|\| >1.26.2, not found in the pkg-config database) |
| diagrams-haddock | 0.4.1.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: diagrams-haddock => base>=4.4 && <4.20) |
| doctest | 0.25.0.2 | Error: [Cabal-7107] Could not resolve dependencies: |
| dynamic-plot | 0.4.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: half-space => base>=4.10 && <4.19) |
| egison | 5.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: exceptions => template-haskell==2.23.0.0/installed-fe91, sweet-egison => template-haskell<2.23) |
| egison-tutorial | 4.1.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: sweet-egison => template-haskell<2.23) |
| eigen | 3.3.7.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: eigen => vector>=0.5 && <0.13) |
| encoding | 0.10.3 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| engine-io | 1.2.23 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: engine-io => base>=4.8 && <4.15) |
| enumerator | 0.4.20 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: enumerator => base>=4.0 && <4.11) |
| espial | 0.0.42 | Yesod/Static.hs:414:22: error: [GHC-39999] • Could not deduce ‘ByteArray.ByteArrayAccess (Digest MD5)’ |
| eventstore | 1.4.3 | Database/EventStore/Internal/Control.hs:95:14: error: [GHC-76037] Not in scope: type constructor or class ‘MonadFix’ |
| extensible | 0.9.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: extensible => hashable>=1.2 && <1.5) |
| extensible-effects | 5.0.0.1 | src/Control/Eff/Internal.hs:369:10: error: [GHC-39999] • Could not deduce ‘Applicative b’ |
| extensible-effects-concurrent | 2.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: extensible-effects-concurrent => text>=1.2 && <1.3) |
| fay | 0.24.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: fay => base>=4.9 && <4.15) |
| fclabels | 2.0.5.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: fclabels => base>=4.5 && <4.19) |
| fltkhs | 0.8.0.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: fltkhs => fltkhs:setup.base>=4.5 && <4.14) |
| freckle-app | 1.27.0.3 | Error: [Cabal-7107] Could not resolve dependencies: |
| free-game | 1.2 | Codec/Picture/RGBA8.hs:80:86: error: [GHC-88464] Variable not in scope: wordToInteger :: Word# -> a0 |
| fsnotify | 0.4.4.0 | src/lib/Data/String/Interpolate/Conversion/TextSink.hs:69:20: error: [GHC-87543] Ambiguous occurrence ‘LT.fromString’. |
| futhark | 0.29.1 | timed out after 900 seconds |
| gf | 3.12 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: gf => ghc-prim>=0.5.0 && <=0.10.0, base => ghc-prim==0.13.0/installed-b8c9) |
| ghc-exactprint | 1.14.3.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: ghc-exactprint => base>=4.22 && <4.23) |
| ghc-lib | 9.14.1.20251220 | compiler/GHC/ThToHs.hs:66:1: error: [GHC-45102] Ambiguous module name ‘GHC.Boot.TH.Syntax’. |
| ghc-lib-parser | 9.14.1.20251220 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hpc => containers>=0.4.1 && <0.8) |
| ghc-lib-parser-ex | 9.14.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hpc => containers>=0.4.1 && <0.8) |
| ghc-mod | 5.8.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: ghc-mod => base<4.10 && >=4.6.0.1) |
| ghc-prof | 1.4.1.14 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: ghc-prof => base>=4.6 && <4.20) |
| ghc-tags-plugin | 1.0.0.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| ghc-tcplugin-api | 0.20.1.1 | Error: [Cabal-7107] Could not resolve dependencies: |
| ghc-tcplugins-extra | 0.5 | Error: [Cabal-7107] Could not resolve dependencies: |
| ghc-typelits-extra | 0.5.4 | Error: [Cabal-7107] Could not resolve dependencies: |
| ghc-typelits-knownnat | 0.8.4 | Error: [Cabal-7107] Could not resolve dependencies: |
| ghc-typelits-natnormalise | 0.9.7 | Error: [Cabal-7107] Could not resolve dependencies: |
| ghcide | 2.15.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: template-haskell => ghc-boot-th==9.12.4/installed-c44e, ghc-boot -bootstrap => ghc-boot-th==9.14. |
| ghcjs-dom-jsffi | 0.9.9.0 | Error: [Cabal-7127] Cannot build the package ghcjs-dom-jsffi-0.9.9.0 because none of the components are available to build: the library is marked as 'buildable: |
| gi-atk | 2.0.29 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package atk>=2.0 && <3, not found in the pkg-config database) |
| gi-cairo | 1.0.31 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package cairo-gobject>=1.0 && <2, not found in the pkg-config database) |
| gi-gdk | 4.0.10 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk4-any, not found in the pkg-config database) |
| gi-gio | 2.0.39 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gio-2.0-any, not found in the pkg-config database) |
| gi-girepository | 1.0.30 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gobject-introspection-1.0-any, not found in the pkg-config database) |
| gi-glib | 2.0.31 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package glib-2.0-any, not found in the pkg-config database) |
| gi-gobject | 2.0.32 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gobject-2.0-any, not found in the pkg-config database) |
| gi-gtk | 4.0.12 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk4-any, not found in the pkg-config database) |
| gi-gtksource | 5.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtksourceview-5-any, not found in the pkg-config database) |
| gi-javascriptcore | 6.0.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package javascriptcoregtk-6.0-any, not found in the pkg-config database) |
| gi-notify | 0.7.30 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package libnotify>=0.7 && <1, not found in the pkg-config database) |
| gi-pango | 1.0.32 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package pango>=1.0 && <2, not found in the pkg-config database) |
| gi-poppler | 0.18.31 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package poppler-glib>=0.18, not found in the pkg-config database) |
| gi-soup | 3.0.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package libsoup-3.0-any, not found in the pkg-config database) |
| gi-vte | 2.91.36 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package vte-2.91-any, not found in the pkg-config database) |
| gi-webkit2 | 4.0.32 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package webkit2gtk-4.0-any, not found in the pkg-config database) |
| gio | 0.13.12.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gio-2.0>=2.16.4, not found in the pkg-config database) |
| git-annex | 10.20261113 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| gitit | 0.16.1 | Network/Captcha/ReCaptcha.hs:48:19: error: [GHC-83865] • Couldn't match expected type ‘text-2.1.4:Data.Text.Internal.Lazy.Text’ |
| glib | 0.13.12.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gobject-2.0-any, not found in the pkg-config database) |
| glirc | 2.41 | dist-newstyle/build/aarch64-osx/ghc-9.12.4/glirc-2.41/setup/setup.hs:68:20: error: [GHC-83865] • Couldn't match type: Distribution.Utils.Path.SymbolicPathX |
| gloss-examples | 1.13.0.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: repa-algorithms => base>=4.8 && <4.21) |
| gnss-converters | 0.3.52 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: word24 => base>=4.7 && <4.15) |
| groundhog | 0.12.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: groundhog => transformers>=0.2.1 && <0.6) |
| groundhog-postgresql | 0.12 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: groundhog-postgresql => vector>=0.10 && <0.13) |
| gsl-random | 0.5.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: gsl-random => vector>=0.7.0.1 && <0.13.0.0) |
| gtk | 0.15.10 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk+-2.0-any, not found in the pkg-config database) |
| gtk-sni-tray | 0.2.1.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk+-3.0-any, not found in the pkg-config database) |
| gtk3 | 0.15.10 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk+-3.0-any, not found in the pkg-config database) |
| hOpenPGP | 3.7.4.1 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| hackport | 0.9.1.0 | configure: error: required <resolv.h> header not found |
| haddock | 2.29.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haddock => base^>=4.13.0.0 \|\| ^>=4.14.0.0 \|\| ^>=4.15.0.0 \|\| ^>=4.16.0.0 \|\| ^>=4.17.0.0 \|\| ^>=4.18 |
| haddock-api | 2.29.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haddock-api => base^>=4.16.0) |
| hadolint | 2.15.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: time==1.14/installed-d1ed, language-docker => time>=1.12.2 && <1.14) |
| hapistrano | 0.4.8.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hapistrano => time>=1.5 && <1.11) |
| happstack-authenticate | 2.6.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: userid => base>=4.6 && <4.21) |
| happstack-hsp | 7.3.7.8 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hsx2hs => template-haskell>=2.7 && <2.20) |
| hashed-storage | 0.5.11 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hashed-storage => base>=4 && <4.8) |
| haskell-gi | 0.27.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gobject-2.0>=2.32, not found in the pkg-config database) |
| haskell-gi-base | 0.26.9 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package glib-2.0-any, not found in the pkg-config database) |
| haskell-language-server | 2.15.0.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| haskell-lsp | 0.24.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haskell-lsp => base>=4.9 && <4.16) |
| haskell-lsp-types | 0.24.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haskell-lsp-types => base>=4.9 && <4.16) |
| haskell-neo4j-client | 0.3.2.4 | src/Database/Neo4j/Types.hs:159:42: error: [GHC-87543] Ambiguous occurrence ‘<>’. |
| haskell-tools-prettyprint | 1.1.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haskell-tools-prettyprint => base>=4.11 && <4.13) |
| haskell-tools-refactor | 1.1.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haskell-tools-refactor => base>=4.11 && <4.13) |
| haskell98 | 2.0.0.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: haskell98 => base>=4.7 && <4.8) |
| haskoin-node | 2.6.0 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| haskoin-store | 1.15.1 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| haste-compiler | 0.6.0.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| hat | 2.9.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hat => haskell-src-exts>=1.18 && <1.19) |
| hbro | 1.7.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package webkitgtk-3.0>=1.8, not found in the pkg-config database) |
| hercules-ci-agent | 0.10.11 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package nix-main>=2.28 && <2.36, not found in the pkg-config database) |
| hie-bios | 0.21.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| highlighting-kate | 0.6.4 | Text/Highlighting/Kate/Common.hs:101:3: error: [GHC-88464] Variable not in scope: |
| hindent | 6.3.0 | compiler/GHC/Tc/Errors/Ppr.hs:44:1: error: [GHC-61948] Could not find module ‘GHC.Internal.TH.Ppr’. |
| hint | 0.9.0.9 | Error: [Cabal-7107] Could not resolve dependencies: |
| hip | 1.5.6.0 | <no location info>: error: Simplifier ticks exhausted |
| hjsonschema | 1.10.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hjsonschema => vector>=0.10 && <0.13) |
| hledger-iadd | 1.3.23 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| hledger-lib | 1.52.4 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| hlibgit2 | 0.18.0.16 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hlibgit2 => hlibgit2:setup.Cabal>=1.9 && <1.25) |
| hlint | 3.10 | compiler/GHC/Tc/Errors/Ppr.hs:44:1: error: [GHC-61948] Could not find module ‘GHC.Internal.TH.Ppr’. |
| hls-plugin-api | 2.15.0.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| hnix | 0.17.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hnix => template-haskell>=2.13 && <2.22) |
| hoogle | 5.0.19.0 | compiler/GHC/Tc/Errors/Ppr.hs:44:1: error: [GHC-61948] Could not find module ‘GHC.Internal.TH.Ppr’. |
| hopenpgp-tools | 0.26.2 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| hpage | 0.12.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hpage => wxcore>=0.12.1.4 && <0.13) |
| hpc | 0.7.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hpc => base>=4.12 && <4.21) |
| hpc-coveralls | 1.0.10 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hpc-coveralls => transformers>=0.4.1 && <0.6) |
| hpqtypes | 1.15.0.0 | Error: .cabal-wrapped: |
| hpqtypes-extras | 1.21.0.0 | Error: .cabal-wrapped: |
| hprotoc | 2.4.17 | Text/ProtocolBuffers/Get.hs:70:68: error: [GHC-61689] Module ‘Control.Monad.Error.Class’ does not export ‘Error’. |
| hruby | 0.5.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package ruby-any, not found in the pkg-config database) |
| hsbencher | 1.20.0.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hsbencher => base>=4.5 && <4.9) |
| hsdev | 0.3.4.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hsdev => vector>=0.11.0.0 && <0.13) |
| hsignal | 0.2.7.5 | clang: error: unsupported option '-msse2' for target 'arm64-apple-darwin' |
| hsimport | 0.11.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: hsimport => text>=0.11.3.1 && <1.3) |
| htsn-import | 0.2.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: groundhog-th => aeson>=0.7 && <2) |
| http-enumerator | 0.7.3.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: http-enumerator => transformers>=0.2 && <0.4) |
| http-proxy | 0.1.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: http-proxy => warp-tls>=3.3 && <3.4) |
| http2-client | 0.10.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: http2-client => base>=4.7 && <4.20) |
| husk-scheme | 3.20 | hs-src/Language/Scheme/Plugins/CPUTime.hs:28:8: error: [GHC-88464] Variable not in scope: |
| hw-json | 1.3.3.1 | /nix/store/v1zb8pqd25hsj0wd748nfczsa8ygciba-clang-wrapper-21.1.8/resource-root/include/immintrin.h:14:2: error: "This header is only meant to be used on x86 and |
| idris | 1.3.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: idris => vector<0.13) |
| ihaskell | 0.13.0.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| imm | 2.1.3.0 | src/main/Database/SQLite.hs:146:27: error: [GHC-18872] • Couldn't match type: Database.Beam.Backend.SQL.SQL92.Sql92ExpressionSelectSyntax |
| influxdb | 1.9.3.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: influxdb => base>=4.11 && <4.21) |
| intero | 0.1.40 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: intero => ghc>=7.8 && <=8.6.5) |
| irc-client | 1.1.2.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: irc-client => tls>=1.3 && <1.6) |
| iteratee | 0.8.9.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: iteratee => transformers>=0.2 && <0.5) |
| json-autotype | 3.1.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: json-autotype => bytestring>=0.9 && <0.11) |
| kioku-cli | 0.13.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: crypton==2.2.6, kioku-core => crypton^>=1.1.4) |
| kioku-core | 0.13.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: kioku-core => crypton^>=1.1.4) |
| kioku-migrate | 0.13.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pg-migrate => crypton>=1.1 && <1.2) |
| language-ats | 1.7.10.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: language-ats => deepseq<1.5) |
| language-puppet | 1.5.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: language-puppet => servant-client>=0.9 && <0.20) |
| launchdarkly-server-sdk | 4.6.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: launchdarkly-server-sdk => zlib>=0.6.2.2 && <0.7) |
| leksah | 0.16.2.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: leksah => base>=4.0.0.0 && <4.11) |
| leksah-server | 0.16.3.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: leksah-server => base>=4.0.0.0 && <4.11) |
| liquidhaskell | 0.9.14.1.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: liquidhaskell-boot => ghc^>=9.14) |
| llvm-extra | 0.13.1 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| llvm-ffi | 21.0.0.2 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| llvm-general | 3.5.1.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: llvm-general => transformers>=0.3.0.0 && <0.5) |
| llvm-tf | 21.0.0.2 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| log-warper | 1.9.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: log-warper => deepseq^>=1.4, pretty => deepseq==1.5.1.0/installed-e519) |
| lorentz | 0.16.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, base-noprelude => base==4.13.0.0) |
| madlang | 4.0.2.16 | Error: [Cabal-7125] Failed to build madlang-4.0.2.16. The failure occurred during the configure step. |
| manifolds | 0.6.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: half-space => base>=4.10 && <4.19) |
| matterhorn | 90000.1.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: matterhorn => vty-crossplatform>=0.2.0.0 && <0.5.0.0) |
| mattermost-api | 90000.1.1 | src/Network/Mattermost/Util.hs:98:19: error: [GHC-83865] • Couldn't match expected type ‘TLSSettings’ |
| mmsyn7ukr | 0.17.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: mmsyn7ukr => base>=4.7 && <4.15) |
| moesocks | 1.0.1.0 | src/Network/MoeSocks/Encrypt.hs:20:61: error: [GHC-61689] Module ‘Control.Monad.Except’ does not export ‘liftIO’. |
| morley | 1.20.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pairing => protolude>=0.2 && <0.3) |
| morte | 1.7.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: morte => optparse-applicative<0.15) |
| nested-routes | 10.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: sets => witherable<0.5) |
| network-protocol-xmpp | 0.5.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package libgsasl>=1.1, not found in the pkg-config database) |
| ngx-export-tools-extra | 1.2.13.1 | configure: error: required <resolv.h> header not found |
| nova-cache | 0.12.0.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: nova-cache => base>=4.22 && <5) |
| octane | 0.20.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: octane => base>=4.9 && <4.11) |
| opencascade-hs | 0.8.0.0 | Error: [Cabal-4345] Missing dependencies on foreign libraries: |
| pandoc-citeproc | 0.17.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pandoc-citeproc => pandoc-types>=1.20 && <1.22) |
| pandora | 0.5.6 | Pandora/Pattern/Operation/Sum.hs:7:1: error: [GHC-87110] Could not find module ‘Pandora.Pattern.Operation.Unit’. |
| pango | 0.13.12.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package pango>=0 && <1.26.0 \|\| >1.26.2, not found in the pkg-config database) |
| persistent-mysql | 2.13.1.6 | Error: [Cabal-7125] Failed to build mysql-0.2.1 (which is required by persistent-mysql-2.13.1.6). The failure occurred during the configure step. The exception |
| peyotls | 0.1.6.10 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: peyotls => x509-validation>=1.5 && <1.6) |
| phonetic-languages-simplified-examples-array | 0.21.0.0 | Phonetic/Languages/Simplified/DataG/Base.hs:107:30: error: [GHC-39999] • Could not deduce ‘Eq b’ |
| phonetic-languages-simplified-generalized-examples-array | 0.19.0.1 | Phonetic/Languages/Simplified/DataG/Base.hs:107:30: error: [GHC-39999] • Could not deduce ‘Eq b’ |
| pinboard | 0.10.3.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pinboard => vector>=0.10.9 && <0.13) |
| plot | 0.2.3.12 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package pango>=0 && <1.26.0 \|\| >1.26.2, not found in the pkg-config database) |
| plugins | 1.6.2.1 | Error: [Cabal-7107] Could not resolve dependencies: |
| potoki | 2.1.4.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: potoki-core => vector>=0.12 && <0.13) |
| potoki-core | 2.3.4.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: potoki-core => vector>=0.12 && <0.13) |
| preamble | 0.0.65 | src/Preamble/Prelude.hs:86:20: error: [GHC-87543] Ambiguous occurrence ‘show’. |
| pred-trie | 0.6.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: sets => witherable<0.5) |
| project-m36 | 1.2.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: ghc => base==4.21.2.0/installed-4943, barbies-th => base>=4.12 && <4.20) |
| protocol-buffers | 2.4.17 | Text/ProtocolBuffers/Get.hs:70:68: error: [GHC-61689] Module ‘Control.Monad.Error.Class’ does not export ‘Error’. |
| protocol-buffers-descriptor | 2.4.17 | Text/ProtocolBuffers/Get.hs:70:68: error: [GHC-61689] Module ‘Control.Monad.Error.Class’ does not export ‘Error’. |
| publicsuffix | 0.20200526 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: publicsuffix => base>=4 && <4.15) |
| purescript | 0.15.15 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: purescript => base>=4.16.2.0 && <4.17) |
| reanimate | 1.1.6.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: transformers==0.6.3.0/installed-9834, reanimate-svg => transformers>=0.3 && <0.6) |
| reanimate-svg | 0.13.0.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: reanimate-svg => transformers>=0.3 && <0.6) |
| repa-examples | 3.4.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: repa-examples => base>=4.8 && <4.21) |
| representable-functors | 3.2.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: representable-functors => transformers>=0.2 && <0.4) |
| rest-core | 0.39.0.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: rest-core => base>=4.5 && <4.12) |
| rest-gen | 0.20.0.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: rest-gen => base>=4.5 && <4.12) |
| scion-browser | 0.5.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: scion-browser => zlib>=0.5 && <0.6) |
| sdl2 | 2.5.6.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package sdl2>=2.0.14, not found in the pkg-config database) |
| secp256k1 | 1.1.2 | src/Crypto/Secp256k1.hs:201:12: error: [GHC-87543] Ambiguous occurrence ‘isSuccess’. |
| seonbi | 0.3.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: seonbi => warp>=3.2 && <3.4) |
| serverless-haskell | 0.12.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-s3 => base>=4.12 && <4.19) |
| sessions | 2008.7.18 | Control/Concurrent/Session/Base/Bool.hs:32:6: error: [GHC-50649] Illegal declaration of a type or class operator ‘:$’ |
| shake-ats | 1.10.4.2 | src/Data/Dependency/Error.hs:24:28: error: [GHC-25897] • Couldn't match type ‘ann’ |
| simple-effects | 0.13.0.0 | src/Import.hs:8:1: error: [GHC-61948] Could not find module ‘Control.Monad.Trans.Error’. |
| simple-log | 0.9.12 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: simple-log => text>=0.11.0 && <2.0.0) |
| snaplet-postgresql-simple | 1.2.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: snaplet-postgresql-simple => base>=4 && <4.14) |
| som | 10.1.11 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: som => deepseq^>=1.4) |
| speculation | 1.5.0.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: speculation => stm>=2.1 && <2.5) |
| splot | 0.3.14 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package cairo>=1.2.0, not found in the pkg-config database) |
| squeal-postgresql | 0.9.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: records-sop => ghc-prim>=0.5 && <0.11, base => ghc-prim==0.13.0/installed-b8c9) |
| srtree | 3.0.0.7 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| stack | 3.11.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: unix==2.8.6.0, ghc-boot => unix==2.8.7.0/installed-f012) |
| stackage-curator | 0.16.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-s3 => base>=4.12 && <4.19) |
| stripe-haskell | 2.6.2 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: stripe-core => text>=1.0 && <1.3) |
| stylish-haskell | 0.15.1.0 | compiler/GHC/Tc/Errors/Ppr.hs:44:1: error: [GHC-61948] Could not find module ‘GHC.Internal.TH.Ppr’. |
| syb-with-class | 0.6.1.14 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: syb-with-class => template-haskell>=2.4 && <2.19) |
| sydtest | 0.33.4.0 | src/Test/Syd/OptParse.hs:785:44: error: [GHC-83865] • Couldn't match type ‘Maybe Threads’ with ‘Threads’ |
| taffybar | 7.4.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package gtk+-3.0-any, not found in the pkg-config database) |
| telegram-api | 0.7.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: telegram-api => servant-client-core>=0.12 && <0.13) |
| text-format | 0.3.2.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: text-format => base>=4.3 && <4.19) |
| text-show-instances | 3.9.11 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: deepseq => base==4.21.2.0/installed-4943, hpc => base>=4.12 && <4.21) |
| threepenny-editors | 0.5.6.1 | src/Data/HasEmpty.hs:53:54: error: [GHC-88464] Variable not in scope: (@) :: Proxy t0 -> t1 -> proxy0 c0 |
| tianbar | 1.2.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package webkit2gtk-4.0-any, not found in the pkg-config database) |
| timeplot | 1.0.33 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package cairo>=1.2.0, not found in the pkg-config database) |
| tls-extra | 0.6.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: tls-extra => tls>=1.1.0 && <1.2.0) |
| too-many-cells | 3.0.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package zlib-any, not found in the pkg-config database) |
| tweet-hs | 1.0.2.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: tweet-hs => bytestring<0.12, unix => bytestring==0.12.2.0/installed-814d) |
| type-natural | 1.3.0.2 | Error: [Cabal-7107] Could not resolve dependencies: |
| uhc-light | 1.1.10.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: fclabels => base>=4.5 && <4.19) |
| uniqueness-periods-vector-examples | 0.15.0.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: uniqueness-periods-vector-examples => base>=4.7 && <4.15) |
| usb-safe | 0.14 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: usb-safe => base>=4 && <4.5) |
| vulkan | 3.27 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| vulkan-utils | 0.5.11.0 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| wai-routes | 0.10.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: wai-routes => wai-extra>=3.0 && <3.1) |
| waterfall-cad | 0.8.0.0 | Error: [Cabal-4345] Missing dependencies on foreign libraries: |
| waterfall-cad-examples | 0.8.0.0 | Error: [Cabal-4345] Missing dependencies on foreign libraries: |
| webkit | 0.14.2.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package webkit-1.0>=1.8, not found in the pkg-config database) |
| weeder | 2.11.0 | Error: [Cabal-7107] Could not resolve dependencies: |
| werewolf | 1.5.2.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: werewolf => optparse-applicative>=0.11 && <0.14) |
| wl-pprint-extras | 3.5.0.5 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: wl-pprint-extras => semigroupoids>=3 && <6) |
| wl-pprint-terminfo | 3.7.1.4 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: wl-pprint-extras => semigroupoids>=3 && <6) |
| wolf | 0.3.48 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: base==4.21.2.0/installed-4943, amazonka-swf => base>=4.12 && <4.19) |
| wx | 0.92.3.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: wxdirect => process>=1.1 && <1.5) |
| wxcore | 0.92.3.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: wxdirect => process>=1.1 && <1.5) |
| xml-enumerator | 0.4.4.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: xml-enumerator => transformers>=0.2 && <0.3) |
| xmobar | 0.51.1 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: pkg-config package pango>=0 && <1.26.0 \|\| >1.26.2, not found in the pkg-config database) |
| xmonad-contrib | 0.18.2 | configure: error: in `/privatesources/xmonad-contrib-0.18.2/dist-newstyle/tmp/src-58310/X11-1.10.3/dist/build': |
| xmonad-extras | 0.17.3 | configure: error: in `/privatesources/xmonad-extras-0.17.3/dist-newstyle/tmp/src-98399/X11-1.10.3/dist/build': |
| yamlscript | 0.3.7.0 | Error: [Cabal-4345] Missing dependency on a foreign library: |
| yesod | 1.6.2.3 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| yesod-auth | 1.6.12.1 | Yesod/Auth/Util/PasswordStore.hs:139:7: error: [GHC-39999] • No instance for ‘memory-0.18.0:Data.ByteArray.Types.ByteArrayAccess |
| yesod-auth-fb | 1.10.1 | Yesod/Auth/Util/PasswordStore.hs:139:7: error: [GHC-39999] • No instance for ‘memory-0.18.0:Data.ByteArray.Types.ByteArrayAccess |
| yesod-auth-hashdb | 1.7.1.7 | Yesod/Auth/Util/PasswordStore.hs:139:7: error: [GHC-39999] • No instance for ‘memory-0.18.0:Data.ByteArray.Types.ByteArrayAccess |
| yesod-bin | 1.6.2.4 | AddHandler.hs:250:71: error: [GHC-83865] • Couldn't match expected type ‘Distribution.Verbosity.Verbosity’ |
| yesod-core | 1.7.0.0 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| yesod-form | 1.7.11 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| yesod-persistent | 1.6.0.9 | Data/Encoding.hs:104:22: error: [GHC-87543] Ambiguous occurrence ‘toList’. |
| yesod-platform | 1.2.13.3 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: yesod-routes => vector>=0.8 && <0.11) |
| yesod-routes | 1.2.0.7 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: yesod-routes => vector>=0.8 && <0.11) |
| yesod-static | 1.6.1.3 | Yesod/Static.hs:414:22: error: [GHC-39999] • Could not deduce ‘ByteArray.ByteArrayAccess (Digest MD5)’ |
| zeolite-lang | 0.24.1.0 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: zeolite-lang => base>=4.9 && <4.20) |
| zoom-cache | 1.2.1.6 | Error: [Cabal-7107] Could not resolve dependencies: (conflict: zoom-cache => transformers>=0.2 && <0.4) |
