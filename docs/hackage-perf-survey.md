# Hackage performance survey

This file gives the compile speed of aihc for the Hackage packages that
compile with aihc in `docs/hackage-survey.md`.
`scripts/hackage-perf-survey.sh` adds packages to the table below.
The unit of size is the lexer token of the source after CPP. Comments and
indentation are not tokens. The tokens that the layout rule inserts are
not in the count. Thus a package that compiles slower than the other
packages has a low number of tokens for each second.

For each package, the script first installs the package and its
dependencies. Then it measures one more install of only the package
with `--reinstall`, with one capability (`+RTS -N1`), with no build
cache, and with `--timing-report`. The default optimization level is 1.
The install builds the library of a package and not its executables.
For a package with no library, the script measures
`aihc build NAME-VERSION` of its executables in an empty build root.

The columns:

- Tokens: the lexer tokens of the modules of the package.
- ktok/s: thousands of tokens for each CPU second of the compile, from
  the parse to the native code. The CPU time includes the C compilers
  that aihc runs. The link is not part of it. With one capability, the
  timing report measures CPU time. Thus other processes on the machine
  do not change the result much. A slower processor, such as an
  efficiency core, still gives a lower result.
- Frontend ktok/s: the same for the parse, the splices, the name
  resolution and the type check.
- Backend ktok/s: the same for the desugar, the optimizer, GRIN and the
  native code.
- Slowest unit: the group of modules with the lowest throughput. Only a
  group with 1000 tokens or more can be the slowest unit. A small group
  gets most of its time from fixed costs.
- Unit ktok/s: the throughput of the slowest unit.
- Alloc B/tok: the bytes that the install process allocates for each
  token.
- Peak heap MB: the peak heap of the install process.
- Commit and Host: the aihc commit and the machine of the measurement.
  A `+` after the commit tells that the checkout had changes.

Run the script with `nix run .#hackage-perf-survey`. Give the names of
packages as arguments to measure those packages. To measure a package
again, give the option `--recheck`. Use `--log-dir DIR` to keep the
timing report of each package. The report gives the time of each stage
for each group of modules.

## Summary

- Packages measured: 50
- Packages that failed: 0
- Packages with fewer than 1000 tokens: 7

A package with fewer than 1000 tokens gets most of its time from fixed
costs. Thus the medians and the lists below do not use these packages.

- Median ktok/s: 1.4
- Median ktok/s of the slowest units: 1.1

The packages with less than a third of the median ktok/s:

- Chart: 0.4 ktok/s
- Chart-diagrams: 0.4 ktok/s
- ListLike: 0.3 ktok/s
- authenticate: 0.4 ktok/s
- aws: 0.4 ktok/s

The slowest units with less than a third of the median ktok/s of the slowest units:

- Cabal: `Distribution.Simple.Setup.Config` at 0.3 ktok/s
- Cabal-syntax: `Language.Haskell.Extension` at 0.2 ktok/s
- Chart: `Graphics.Rendering.Chart.Plot.AreaSpots` at 0.3 ktok/s
- GLFW-b: `Graphics.UI.GLFW.Types` at 0.2 ktok/s
- HaXml: `Text.XML.HaXml.Schema.XSDTypeModel` at 0.3 ktok/s
- JuicyPixels: `Codec.Picture.Saving` at 0.3 ktok/s
- aivika: `Simulation.Aivika.Server` at 0.3 ktok/s
- aws: `Aws.DynamoDb.Commands.Table` at 0.2 ktok/s

## Packages

| Package | Version | Tokens | ktok/s | Frontend ktok/s | Backend ktok/s | Slowest unit | Unit ktok/s | Alloc B/tok | Peak heap MB | Commit | Host | Error |
| ------- | ------- | -----: | -----: | --------------: | -------------: | ------------ | ----------: | ----------: | -----------: | ------ | ---- | ----- |
| BNFC | 2.9.6.3 | 93916 | 1.7 | 23.7 | 1.8 | `BNFC.TypeChecker` | 1.3 | 1381003 | 317 | 652b609ab | Darwin-arm64 | |
| Cabal | 3.18.2.0 | 181459 | 0.9 | 24.3 | 0.9 | `Distribution.Simple.Setup.Config` | 0.3 | 2681089 | 845 | 652b609ab | Darwin-arm64 | |
| Cabal-syntax | 3.18.2.0 | 105530 | 0.6 | 16.1 | 0.6 | `Language.Haskell.Extension` | 0.2 | 4811163 | 3247 | 652b609ab | Darwin-arm64 | |
| Chart | 1.9.5 | 34047 | 0.4 | 0.7 | 1.4 | `Graphics.Rendering.Chart.Plot.AreaSpots` | 0.3 | 4761188 | 683 | 652b609ab | Darwin-arm64 | |
| Chart-diagrams | 1.9.5.1 | 4988 | 0.4 | 1.6 | 0.6 | `Graphics.Rendering.Chart.Backend.Diagrams` | 0.4 | 6860205 | 664 | 652b609ab | Darwin-arm64 | |
| Diff | 2.0.1 | 4595 | 2.3 | 15.1 | 2.7 | `Data.Algorithm.DiffOutput` | 1.3 | 1263778 | 136 | 652b609ab | Darwin-arm64 | |
| GLFW-b | 3.3.9.1 | 13539 | 0.7 | 9.0 | 0.8 | `Graphics.UI.GLFW.Types` | 0.2 | 3097382 | 405 | 652b609ab | Darwin-arm64 | |
| GLUT | 2.7.0.16 | 23869 | 2.1 | 18.6 | 2.3 | `Graphics.UI.GLUT.Callbacks.Window` | 1.1 | 1259571 | 426 | 652b609ab | Darwin-arm64 | |
| Glob | 0.10.2 | 7319 | 1.6 | 13.8 | 1.9 | `System.FilePath.Glob.Match` | 1.6 | 1543425 | 234 | 652b609ab | Darwin-arm64 | |
| HTF | 0.15.0.2 | 24674 | 1.1 | 9.7 | 1.3 | `Test.Framework.TestReporter` | 1.1 | 2578555 | 620 | 652b609ab | Darwin-arm64 | |
| HTTP | 4000.5.0 | 23538 | 1.6 | 23.6 | 1.7 | `Network.Browser` | 1.2 | 1455886 | 331 | 652b609ab | Darwin-arm64 | |
| HUnit | 1.6.2.0 | 2811 | 1.3 | 10.2 | 1.5 | `Test.HUnit.Base` | 1.9 | 2471355 | 167 | 652b609ab | Darwin-arm64 | |
| HaTeX | 3.23.0.2 | 28675 | 0.9 | 19.3 | 0.9 | `Text.LaTeX.Base.Syntax` | 0.6 | 2730225 | 396 | 652b609ab | Darwin-arm64 | |
| HaXml | 1.25.14 | 87408 | 1.7 | 25.6 | 1.8 | `Text.XML.HaXml.Schema.XSDTypeModel` | 0.3 | 1324762 | 373 | 652b609ab | Darwin-arm64 | |
| HsOpenSSL | 0.11.7.11 | 25771 | 1.5 | 24.4 | 1.6 | `OpenSSL.X509.Revocation` | 1.3 | 1635783 | 252 | 652b609ab | Darwin-arm64 | |
| IntervalMap | 0.7.0.0 | 23838 | 5.2 | 42.3 | 5.9 | `Data.IntervalMap.Interval` | 2.9 | 601730 | 238 | 652b609ab | Darwin-arm64 | |
| JuicyPixels | 3.3.10 | 73316 | 0.8 | 25.4 | 0.9 | `Codec.Picture.Saving` | 0.3 | 2379363 | 404 | 652b609ab | Darwin-arm64 | |
| ListLike | 4.7.8.4 | 12965 | 0.3 | 10.5 | 0.3 | `Data.ListLike.Instances` | 0.4 | 6805839 | 369 | 652b609ab | Darwin-arm64 | |
| MissingH | 1.6.0.3 | 28265 | 1.4 | 27.4 | 1.5 | `System.IO.HVFS` | 1.0 | 1961637 | 349 | 652b609ab | Darwin-arm64 | |
| MonadRandom | 0.6.2.1 | 4306 | 1.6 | 10.9 | 1.9 | `Control.Monad.Random.Class` | 1.0 | 1672546 | 225 | 652b609ab | Darwin-arm64 | |
| OneTuple | 0.4.3 | 110 | 0.3 | 0.4 | 2.9 | `Data.Tuple.Solo` | 0.2 | 11408573 | 69 | 652b609ab | Darwin-arm64 | |
| QuickCheck | 2.19.0.0 | 30909 | 1.6 | 25.6 | 1.7 | `Test.QuickCheck.Gen` | 1.2 | 1462231 | 309 | 652b609ab | Darwin-arm64 | |
| SHA | 1.6.4.4 | 7511 | 1.3 | 23.1 | 1.4 | `Data.Digest.Pure.SHA` | 1.3 | 1751736 | 254 | 652b609ab | Darwin-arm64 | |
| StateVar | 1.2.2 | 1022 | 2.7 | 5.0 | 5.8 | `Data.StateVar` | 2.7 | 1587286 | 66 | 652b609ab | Darwin-arm64 | |
| Yampa | 0.15.1 | 17691 | 3.8 | 28.4 | 4.4 | `FRP.Yampa.Event` | 3.6 | 660546 | 203 | 652b609ab | Darwin-arm64 | |
| acid-state | 0.17.0 | 12858 | 1.2 | 16.2 | 1.3 | `Data.Acid.Log` | 1.3 | 2058240 | 370 | 652b609ab | Darwin-arm64 | |
| ad | 4.5.6 | 66156 | 1.8 | 36.4 | 1.9 | `Numeric.AD.Newton` | 1.0 | 1518150 | 328 | 652b609ab | Darwin-arm64 | |
| adjunctions | 4.4.4 | 8566 | 2.0 | 13.4 | 2.4 | `Data.Functor.Adjunction` | 1.8 | 1361177 | 247 | 652b609ab | Darwin-arm64 | |
| aeson | 2.3.3.0 | 63938 | 1.3 | 31.2 | 1.4 | `Data.Aeson.Encoding.Internal` | 0.8 | 1859318 | 668 | 652b609ab | Darwin-arm64 | |
| aeson-pretty | 0.8.11 | 794 | 0.6 | 2.0 | 0.9 | `Data.Aeson.Encode.Pretty` | 0.6 | 6341197 | 178 | 652b609ab | Darwin-arm64 | |
| aivika | 6.2 | 95309 | 1.4 | 33.9 | 1.5 | `Simulation.Aivika.Server` | 0.3 | 1632704 | 432 | 652b609ab | Darwin-arm64 | |
| alex | 3.5.4.2 | 27757 | 1.9 | 26.8 | 2.0 | `Main` | 0.9 | 1220613 | 238 | 652b609ab | Darwin-arm64 | |
| amqp | 0.24.0 | 13624 | 0.9 | 12.4 | 1.0 | `Network.AMQP.Types` | 0.4 | 2744487 | 484 | 652b609ab | Darwin-arm64 | |
| ansi-terminal | 1.1.5 | 2544 | 2.1 | 10.4 | 2.6 | `System.Console.ANSI` | 3.4 | 1300495 | 123 | 652b609ab | Darwin-arm64 | |
| ansi-terminal-game | 1.9.4.0 | 6886 | 0.7 | 10.1 | 0.8 | `Terminal.Game.Layer.Imperative` | 0.8 | 3345861 | 361 | 652b609ab | Darwin-arm64 | |
| ansi-terminal-types | 1.1.3 | 1856 | 1.0 | 7.2 | 1.2 | `System.Console.ANSI.Codes` | 3.4 | 3073608 | 171 | 652b609ab | Darwin-arm64 | |
| ansi-wl-pprint | 1.1.1 | 433 | 1.8 | 1.8 | 75.7 | `Text.PrettyPrint.ANSI.Leijen` | 1.8 | 3402081 | 78 | 652b609ab | Darwin-arm64 | |
| appar | 0.1.8 | 916 | 1.4 | 3.8 | 2.2 | `Text.Appar.Parser` | 2.9 | 2758549 | 106 | 652b609ab | Darwin-arm64 | |
| arbtt | 0.12.0.3 | 37927 | 0.7 | 19.0 | 0.8 | `Main` | 0.6 | 3528647 | 544 | 652b609ab | Darwin-arm64 | |
| assoc | 1.1.1 | 568 | 1.7 | 2.2 | 6.9 | `Data.Bifunctor.Assoc` | 1.0 | 2064330 | 63 | 652b609ab | Darwin-arm64 | |
| async | 2.2.6 | 4342 | 1.7 | 13.0 | 2.0 | `Control.Concurrent.Async.Internal` | 2.3 | 1652279 | 214 | 652b609ab | Darwin-arm64 | |
| attoparsec | 0.14.4 | 16247 | 1.4 | 24.7 | 1.4 | `Data.Attoparsec.Text` | 0.5 | 1918046 | 290 | 652b609ab | Darwin-arm64 | |
| authenticate | 1.3.5.2 | 2979 | 0.4 | 3.1 | 0.5 | `Web.Authenticate.OpenId` | 0.9 | 6352602 | 487 | 652b609ab | Darwin-arm64 | |
| auto-update | 0.2.8 | 2749 | 1.9 | 9.5 | 2.4 | `Control.Reaper` | 2.5 | 1486597 | 116 | 652b609ab | Darwin-arm64 | |
| aws | 0.25.3 | 44466 | 0.4 | 12.5 | 0.5 | `Aws.DynamoDb.Commands.Table` | 0.2 | 9302879 | 855 | 652b609ab | Darwin-arm64 | |
| base-compat | 0.15.0 | 2388 | 3.4 | 5.4 | 9.3 | `Data.List.NonEmpty.Compat` | 5.6 | 1049479 | 79 | 652b609ab | Darwin-arm64 | |
| base-compat-batteries | 0.15.0 | 2081 | 2.3 | 3.8 | 6.1 | `Data.List.NonEmpty.Compat` | 35.0 | 1162948 | 89 | 652b609ab | Darwin-arm64 | |
| base-orphans | 0.9.4 | 39 | 0.2 | 0.2 | 5.6 | `Data.Orphans` | 0.2 | 26713682 | 59 | 652b609ab | Darwin-arm64 | |
| base-prelude | 1.6.1.1 | 856 | 2.1 | 3.0 | 7.0 | `BasePrelude` | 1.4 | 1616729 | 65 | 652b609ab | Darwin-arm64 | |
| base-unicode-symbols | 0.2.4.2 | 2193 | 3.5 | 8.6 | 5.8 | `Prelude.Unicode` | 3.6 | 986282 | 88 | 652b609ab | Darwin-arm64 | |
