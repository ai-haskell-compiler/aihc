# Shared build cache

The shared build cache lets two build roots use the same compiled units.
For example, a project has a `main` checkout and a Git worktree.
A build in the worktree uses the units that the build in `main` compiled.
It does not compile them again, and on APFS, Btrfs, and XFS it does not make a second copy of their disk blocks.

The cache can also use a remote store: a directory, an HTTP server, an S3 or R2 bucket, or an SSH host.
The cache does not use a server process on the local machine.

## What the cache keeps

The store already keeps the installed dependencies, and all build roots share the store.
The local cache is for the local packages.
Each build root compiles its local packages in its own `.aihc-target`.
A remote store also keeps the store packages, such as the Hackage packages and the core libraries.
See [Store packages in a remote store](#store-packages-in-a-remote-store).

A local package compiles in units.
A unit is a group of modules that import each other.
Each unit writes two stamps in `.aihc-target/<target>/<package>/.units/`: a resolve stamp and a unit stamp.
A stamp records the digests of the inputs of the unit and the SHA-256 digest of each artifact.
A stamp records no time and no absolute path.
Thus a stamp from one build root is correct in a different build root.

The cache keeps each stamp with its artifacts.
An artifact in the cache is a blob: a read-only file with its SHA-256 digest as its name.

## Layout

The cache root is the `cas` directory of the store: `~/.cache/aihc/store/cas` by default.
A build with `--store DIR` uses `DIR/cas`.

```text
~/.cache/aihc/store/cas/
  blobs/ab/ab12…       artifact bytes, by SHA-256, read-only
  actions/3f/3f9c…/…   the entries of an action key, by the digest of the stamp
  roots/<hash>         a file with the path of one build root
  tmp/                 new files before their rename
  gc.lock, gc.stamp    the lock and the time of the last collection
  stats.log            the hits, misses, and new bytes of each build
```

AIHC writes each file in `tmp/` and then renames it to its final name.
If two processes write the same entry, both write the same bytes.
Thus a write needs no lock.

## Keys

The action key of a unit is the SHA-256 digest of these items:

| Item | Source |
| --- | --- |
| Compiler and target | The digest of the `aihc` executable, the target, and the identity of the C toolchain |
| Options | The frontend options, and for a unit stamp, the backend options and the kept outputs |
| Package | The name and the version |
| Unit | The path of the stamp in the package |
| Inputs | The inputs of the stamp: the source digests, the scope and type digests of the imports, and the options |

The identity of the C toolchain comes from what the tools do, not from their paths.
It has these parts:

- The version text of the C compiler, without the line `InstalledDir`.
- The predefined macros of the C compiler for the target, and the macros of the standard C headers.
- The declarations of the standard C headers.
- The version text of the archiver, without the line `Host CPU`.
  If the archiver has no version text, the identity has the digest of its executable.

Thus two machines with the same compiler, C library, and archiver use the same keys.
The paths of the tools can be different.
A wrapper that adds a macro, such as `-D_FORTIFY_SOURCE=2`, gives different keys.
A different C library also gives different keys.
Each AIHC process computes the identity one time.
This takes approximately 0.2 seconds.

The store keys of the installed packages also contain this identity.

The backend of a unit can read the optimizer interfaces of other modules.
These interfaces are not in the key.
Thus a key can have more than one entry.
AIHC tries the 8 most recently used entries of a key, and the stamp check accepts one or none of them.

The key names a package only by its name and its version.
The store can have more than one entry for that version, for example one for each value of a cabal flag.
Thus the stamp check also compares the store entry of each interface with the entry that the build uses.
If they are different, it compares the interface in the entry that the build uses with the recorded digest.

A unit uses only a part of each interface: the declarations of the values that it can reach.
Each unit records these values and the digest of each part that it used.
If an interface changed but the parts that the unit used did not, the stamp check accepts the unit.
A new line in a module changes only the source locations in its interface.
Thus the units that import the module do not compile again.
A build with `--info-table-map`, `--lto`, `--keep-core`, or `--remarks` writes these locations, or keeps the full interface.
Such a build compiles a unit again after each change to an interface that the unit read.

## Build procedure

For each unit of a local package, AIHC does these steps:

1. If the stamp in `.aihc-target` matches the inputs, use the artifacts in `.aihc-target`.
2. If not, find the entries of the action key in the local cache.
   If the local cache has none, get the entry and its blobs from the remote store.
3. Put the blobs of an entry in `.aihc-target`, and write its stamp.
   Then do the stamp check of step 1 again.
   If the check accepts the artifacts, use them, and show the warnings of the unit again.
4. If no entry passes the check, compile the unit.
   Then put the stamp and the artifacts in the local cache.
   If the remote store accepts writes, put them there too.

A cache hit gives the same digests as a compile.
Thus the units that import a unit from the cache also find their keys in the cache.

Use `-v` to see each unit that comes from the cache and the count of hits and misses of the build.

## Files without copies

AIHC puts a blob in `.aihc-target` as a copy-on-write clone: `clonefile` on APFS, and `FICLONE` on Btrfs and XFS.
The clone and the blob share their disk blocks.
A write to one file does not change the other file.
On a different file system, AIHC copies the blob.

AIHC does not use hard links.
A compiler step, such as the C compiler, can write into an output file in place.
With a hard link, that write would change the blob.

## Garbage collection

### Safety rules

Garbage collection can cause a cache miss.
It cannot cause an incorrect build.
These rules make this true:

1. If an entry names a blob that is not in the cache, the lookup is a miss.
   AIHC removes the entry and compiles the unit.
2. The collector does not remove a file that is newer than the grace period.
   The default grace period is 1 hour.
   This rule keeps the files of a build that runs at the same time.
3. A write of a blob that is already in the cache sets the modification time of the blob to now.
   Thus a new entry does not name a blob that the collector is about to remove.

### Live entries

An entry stays for one of two reasons:

- **A build root uses it.**
  Each build root records its path in `roots/` when it first uses the cache.
  The collector reads the stamps under each build root.
  It keeps each entry whose stamp is the same as one of these stamps.
  If a build root is not there, the collector removes its record.
  Thus `git worktree remove` also releases the entries of the worktree.
- **A build used it recently.**
  The modification time of an entry is the time of its last use.
  A hit updates this time when it is more than 1 hour old.
  AIHC does not use the access time of the file system, because many systems do not update it.

### Procedure

1. Keep all entries that a build root uses.
2. Add the other entries, the most recently used first, while the cache stays at or below its size limit.
   The size of an entry is the size of its blobs.
   A blob that two entries share counts one time.
3. Keep each blob that a kept entry names.
4. Remove the other entries and blobs that are older than the grace period.

If the entries of the build roots are larger than the limit, the collector keeps them all.
`aihc cache gc` then shows a warning.

A cloned blob shares its blocks with a build root.
Thus the size that the collector shows is a maximum.

### When the collector runs

There is no server process.
At the end of each build that uses the cache, AIHC starts a collection if one of these conditions is true:

- The builds added more than 10% of the size limit since the last collection.
- The last collection was more than 24 hours ago.

The collector takes `gc.lock` without a wait.
If a different process has the lock, the collector does nothing.

## Remote stores

| URL | Store | Collection |
| --- | --- | --- |
| `file:///path` | The directory `/path/zstd`, with the layout of a local cache, for example on a shared disk. | Run `aihc cache gc --dir /path/zstd`. It has no build roots, so it uses only the time of last use. |
| `http://host/prefix`, `https://host/prefix` | A server with the HTTP cache protocol of Bazel: `GET`, `HEAD`, and `PUT` of `zstd/ac/KEY` and `zstd/cas/DIGEST`. An example is `bazel-remote`. | The server collects. For example, `bazel-remote` removes the least recently used files. |
| `s3://bucket/prefix` | An S3 bucket. For R2 or a different S3 service, set `AWS_ENDPOINT_URL`. | Add a lifecycle rule that removes the old objects, for example after 7 days. See [Objects of an S3 store](#objects-of-an-s3-store). |
| `ssh://[user@]host[:port]/path` | The command `aihc cache serve --stdio --dir /path/zstd` on the host, through `ssh`. | `aihc cache serve` collects the directory when its 24 hours are over. |

A remote store keeps one entry for each key: the last one that a build wrote.

AIHC gets a blob from a remote store only if the SHA-256 digest of its bytes is the name of the blob.

### Objects of an S3 store

An S3 service has a price for each request.
Thus an S3 store keeps the entry of a unit and all blobs of the unit in one object, `prefix/zstd/ac/KEY`.
A lookup of a unit is one `GET`, and an upload of a unit is one `PUT`.
Two entries do not share blobs in the bucket, so the bucket uses more storage.
The blobs of the object are one zstd frame.

A store package has two objects: its entry in `prefix/zstd/ac/` and its archive in `prefix/zstd/cas/`.

A lifecycle rule counts the age of an object from its upload, not from its last use.
When the rule removes an object that builds use, the next build with write access compiles the unit and uploads the object again.

### Compression

A remote store, except an S3 store, keeps each blob of a unit as one zstd frame at level 3.
The name of the blob is the SHA-256 digest of the raw bytes, not of the frame.
AIHC compresses a blob before the upload.
After a download, it decompresses the blob and then checks the digest and the size.
If a blob does not decompress, the lookup is a miss.
AIHC then compiles the unit, and the build continues.

The local cache keeps the raw bytes.
AIHC puts a local blob in a build root as a copy-on-write clone.
A clone must have the same bytes as the artifact.

AIHC does not compress the entries.
An entry is a small CBOR record with the stamp and the digests of the blobs.

The blobs of a build are mostly ELF objects and binary interfaces.
On 371 unit blobs of a build, zstd at level 3 changes 150 MB to 18 MB.
The compression of these blobs takes 0.48 s on one processor.

| Method | Size | Time on one processor |
| --- | --- | --- |
| None | 150 MB | |
| lz4 | 36 MB | 0.27 s |
| zstd at level 1 | 20 MB | 0.41 s |
| zstd at level 3 | 18 MB | 0.48 s |
| zstd at level 9 | 15 MB | 2.5 s |
| zstd at level 19 | 12 MB | 70 s |

For `http://` and `https://`, a `PUT` of a blob has the header `Content-Encoding: zstd` and the header `X-Digest-SizeBytes` with the raw size.
A `GET` of a blob has the header `Accept-Encoding: zstd`.
With these headers, `bazel-remote` decompresses an upload and checks its digest.
The server can also give the raw bytes of a blob.
AIHC accepts the raw bytes when they have the digest.

### Layout of the remote stores

The compressed layout is below a `zstd` part of the path of each store.
aihc 0.3.6 and older versions keep raw blobs without this part.
Thus the two layouts do not share objects.
The action key contains the digest of the compiler.
Thus two versions of AIHC do not share entries in any layout.

| Store | aihc 0.3.6 | Current layout |
| --- | --- | --- |
| `file:///path` | `/path/blobs/`, `/path/actions/` | `/path/zstd/blobs/`, `/path/zstd/actions/` |
| `http://host/prefix` | `prefix/ac/KEY`, `prefix/cas/DIGEST` | `prefix/zstd/ac/KEY`, `prefix/zstd/cas/DIGEST` |
| `s3://bucket/prefix` | `prefix/gen/YYYY-MM/` | `prefix/zstd/ac/KEY`, `prefix/zstd/cas/DIGEST` |
| `ssh://host/path` | `aihc cache serve --dir /path` | `aihc cache serve --dir /path/zstd` |

The server of an `ssh://` store keeps the bytes that it gets.
Thus an older `aihc` on the host can serve the compressed layout.

`bazel-remote` ignores the part of the path before `ac/` and `cas/`.
It keeps each blob by the digest of its raw bytes, so the two layouts share its blobs.
This is safe, because the server checks the digest of each upload.

When no build uses the old layout, remove it.
For S3, the lifecycle rule removes `prefix/gen/`, and also `prefix/gen-zstd/` of aihc 1.2.0 and older versions.
For a directory, remove `/path/blobs`, `/path/actions`, and the other files of the old layout yourself.

The size limit of a collection counts the raw size of the blobs.
A directory of compressed blobs thus uses less disk space than its limit.

If the remote store fails, AIHC shows one warning and continues the build without the remote store.
An HTTP or S3 server can have a short fault: it refuses or closes a connection, or it gives the status 408, 429, or 5xx.
AIHC then waits for one second and makes the request one more time.
It does this for at most 20 requests of a build, and it does not do this after a timeout.

Uploads run in the background.
At most 16 requests of all uploads run at one time.
The build waits for the uploads before it stops.

## Store packages in a remote store

A remote store also keeps the packages of the store.
Thus a machine with an empty store does not compile the Hackage packages and the core libraries.
It gets them from the remote store.

A store package has many small files, and each request to a remote store takes a long time.
Thus a store package is one archive and not one blob for each file.
A store package then costs two requests.

The key of a store package is the name of its store entry with all digits of its fingerprint.
The fingerprint contains the identity of the compiler and of the C toolchain, the options, the flags, the source, and the keys of the dependencies.
Thus two machines get the same keys only when they have the same `aihc` executable and the same C toolchain.

The key of a store package needs the keys of its dependencies, but not their store entries.
Thus AIHC computes all keys first, and the store packages download at the same time.

AIHC does these steps for a store package that is not in the store:

1. Get the entry of the key from the remote store.
   The entry names each directory and each file of the store package, with the size of each file.
   It also names the archive of the package.
   The archive is one blob with the bytes of all files, one file after the other.
2. Download the archive, and write its files into a temporary directory in the store.
   AIHC refuses an archive that does not have its digest and the size of all files.
3. Read the manifest of the package.
   If the manifest names a different store entry, or the entry does not have the outputs that the build needs, AIHC compiles the package.
4. Rename the temporary directory to the store entry.

A store package from the remote store does not go into the local cache.
The store is the local copy of the store packages.

When the remote store accepts writes, AIHC puts each store package that it compiled in the remote store.
It does this at the end of the build, after the store package goes into the store.
It puts the archive first and the entry last.
Thus a build that reads the entry finds its archive.
AIHC does not put these store packages in the remote store:

- A package without code, from `--no-code`.
- A package with kept outputs, from `--keep-core`, `--remarks`, `--keep-grin`, `--keep-lir`, or `--keep-native`.
- A package with a symbolic link.

The key of a store package does not contain these flags.
Thus the remote store keeps only the form of a package that each build with code can use.

To fill a remote store, run a build with `write = true` and an empty store.
A store package that is already in the store does not go into the remote store.

To keep only the units of the local packages in a remote store, set `store-packages = false`.

## Configuration

The configuration file is `~/.config/aihc/cache.toml`.
All keys are optional.

```toml
[local]
enabled = true
path = "~/.cache/aihc/store/cas"  # default: the cas directory of the store
max-size = "10GiB"
grace-period = "1h"

[remote]
url = "s3://aihc-cache/team"
write = false                     # true: builds put their units in the remote store
public-url = "https://cache.example.com"  # S3 only: read without credentials
store-packages = true             # false: the remote store keeps only the units of local packages
```

Sizes take the units `B`, `KiB`, `MiB`, `GiB`, `TiB`, `KB`, `MB`, `GB`, and `TB`.
Durations take the units `s`, `m`, `h`, and `d`.

| Environment variable | Effect |
| --- | --- |
| `AIHC_CACHE=off` | Do not use the cache. `AIHC_CACHE=on` uses it. |
| `AIHC_CACHE_DIR=DIR` | Use `DIR` as the local cache root. |
| `AIHC_CACHE_REMOTE=URL` | Use `URL` as the remote store. An empty value removes the remote store. |
| `AIHC_CACHE_READONLY=1` | Do not write to the remote store. |
| `AIHC_CACHE_PUBLIC_URL=URL` | Use `URL` as the public URL of an S3 remote store. An empty value removes the public URL. |
| `AIHC_CACHE_SSH_COMMAND=CMD` | Run `CMD` instead of `aihc` on an SSH host. |

For S3, AIHC reads `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, and `AWS_SESSION_TOKEN`.
It reads the endpoint from `AWS_ENDPOINT_URL`, and the region from `AWS_REGION` or `AWS_DEFAULT_REGION`.
Without a region, AIHC uses `auto` with an endpoint, and `us-east-1` without an endpoint.

### Public read access to an S3 store

An S3 store can also have a public URL.
The public URL gives each object of the bucket without a signature.
For example, `https://cache.example.com/team/zstd/ac/KEY` gives the object `team/zstd/ac/KEY`.
For R2, connect a custom domain to the bucket.
R2 then gives `GET` and `HEAD` to all users, and it refuses `PUT`.

If `AWS_ACCESS_KEY_ID` or `AWS_SECRET_ACCESS_KEY` is not set, AIHC reads through the public URL.
It then does not write to the store, and it ignores `write = true`.
Thus a job without credentials, such as a pull request from a fork, reads the units and shows no error.
If the credentials are set, AIHC uses the S3 API and does not use the public URL.

For SSH, AIHC uses the `ssh` command with `BatchMode=yes`.
Thus it uses your SSH configuration and keys, and it does not ask for a password.

## Commands

| Command | Effect |
| --- | --- |
| `aihc cache stats` | Show the size, the entries, the hits and misses, and the build roots. |
| `aihc cache gc` | Collect now. |
| `aihc cache gc --max-size 5GiB` | Collect to a different size limit. |
| `aihc cache gc --keep-compilers 2` | Also remove the entries of all compilers except the 2 most recently used. |
| `aihc cache gc --dry-run` | Show what the collector removes, and remove nothing. |
| `aihc cache serve --stdio --dir DIR` | Serve the cache in `DIR` on the standard streams. The `ssh://` store uses this command. |

Each command takes `--store DIR` for the cache of a different store and `--dir DIR` for a cache directory.

## Limits

- A remote store that all users can write to is not safe.
  One user can put incorrect artifacts in the builds of a different user.
  Let only CI write to a shared remote store.
- The key has the inputs that the stamp check of a build root uses, and no other inputs.
  For example, a Template Haskell splice can read a file with `runIO` and not call `addDependentFile`.
  If this file changes, the key does not change, as the stamp check of a build root does not see the change.
- A new build root does not find a unit in the cache if a splice of the unit calls `addDependentFile`.
  Only the stamp of an earlier build names the files that are in the key.
- The local cache keeps units only.
  AIHC makes the archive of a local package and links each executable again in each build root.
- A store package from the remote store still needs its Hackage release.
  AIHC reads the source to compute the key.
  The configure script of the package runs only when the lookup is a miss.
- A lookup in a remote store costs one request for each unit, one after the other, through the import order.
- AIHC for `wasm32-wasip3` cannot use the HTTP and S3 stores.
