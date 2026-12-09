# Shared build cache

!!! warning "Design"
    This page is a design.
    AIHC does not have the shared build cache yet.
    The commands and the configuration on this page do not work yet.

The shared build cache lets two build roots use the same compiled units.
For example, a project has a `main` checkout and a worktree.
A build in the worktree uses the units that the build in `main` compiled.
It does not compile them again, and it does not make a second copy of their files.

The cache can also use a remote store: a directory, an HTTP server, S3 or R2, or an SSH host.
The cache does not use a server process on the local machine.

## What the cache keeps

The store already keeps the installed dependencies, and all build roots share it.
The gap is the local packages.
Each build root compiles its local packages in its own `.aihc-target`.

A local package compiles in units.
A unit is a group of modules that import each other.
Each unit writes a stamp in `.aihc-target/<package>/.units/`.
The stamp records these items:

- the digests of the inputs: the sources, the scope of each import, and the options
- the size and the SHA-256 digest of each artifact
- for the backend, the digests of the interfaces that the backend read

A stamp records no time and no absolute path.
Thus a stamp from one build root is correct in a different build root.
The cache keeps the stamps and the artifacts in one location, where all build roots can find them.

## Layout

The default cache root is `~/.cache/aihc/cas`.

```text
~/.cache/aihc/cas/
  blobs/ab/ab12…     artifact bytes, by SHA-256, read-only
  actions/3f/3f9c…   action key -> unit stamp (CBOR)
  roots/<hash>       symbolic link to a build root
  tmp/               new files before the rename
  gc.lock            lock of the garbage collector
  stats.log          bytes added by each build
```

A process writes each file in `tmp/` and then renames it to its final name.
If two processes write the same entry, both write the same bytes.
Thus the cache needs no lock for a write.

## Keys

The action key of a unit is the SHA-256 digest of these items:

| Item | Source |
| --- | --- |
| Compiler identity | The digest of the `aihc` executable, or `AIHC_COMPILER_IDENTITY` |
| Artifact format | `packageArtifactFormatVersion` |
| Package | The name, the version, the flags, and the target |
| Unit inputs | The sorted inputs of the unit stamp |

The backend reads interfaces that it finds while it compiles.
Thus the full key of the backend is not known before the compile.
The cache uses two steps for the backend:

1. Key 1 is the digest of the frontend inputs and the backend options.
   Key 1 gives a list of candidates.
2. Each candidate is a set of interface digests and a result key.
   The first candidate whose interface digests are the current digests gives the result.

A package manifest makes a package with no change fast.
Its key is the digest of all source digests of the package and the identities of its dependencies.
Its value is the list of all unit stamps of the package.
Thus one lookup gives the full package.

## Build procedure

For each unit, AIHC does these steps:

1. If the stamp in `.aihc-target` matches, use the artifacts in `.aihc-target`.
   AIHC does this now.
2. Find the action key in the local cache, and then in each remote cache.
3. If the cache has the key, put the artifacts in `.aihc-target`.
   Then write the stamp, and show the warnings of the unit again.
4. If the cache does not have the key, compile the unit.
   Then put the stamp and the artifacts in the local cache.
   If the remote cache accepts writes, put them there too.

A remote hit also goes into the local cache.

A cache hit gives the same digests as a compile.
Thus the units that import a unit from the cache also find their keys in the cache.

## Files without copies

AIHC puts an artifact in `.aihc-target` with the first method that works:

1. A clone: `clonefile` on APFS, or `FICLONE` on Btrfs and XFS.
   The two files share their disk blocks, and a write to one file does not change the other file.
2. A hard link.
   AIHC uses a hard link only on the same file system.
   The cache file is read-only, and AIHC always writes a new file and renames it.
   Thus no build can write into a cache file.
3. A copy.

A later version can read the artifacts directly from `blobs/`.
Then `.aihc-target` keeps only the stamps and the outputs that the user asks for.

## Garbage collection

### Safety rules

Garbage collection can make a cache miss.
It must not make an incorrect build.
These rules make this true:

1. If an action names a blob that is not in the cache, the lookup is a miss.
   AIHC removes the action and compiles the unit.
2. The collector does not remove a file that is newer than the grace period.
   The default grace period is 1 hour.
   This rule keeps the files of a build that runs now.
3. A write of a blob that is already in the cache sets the modification time of the blob to the current time.
   Thus a new action does not name a blob that the collector is about to remove.

### Live entries

An entry stays for one of two reasons:

- **A build root uses it.**
  Each build root makes a link in `roots/` one time.
  The collector reads the unit stamps under each root, and it keeps all actions and blobs that they name.
  If a root is not there, the collector removes its link.
  Thus `git worktree remove` also releases the entries of the worktree.
- **A build used it recently.**
  Each action records the time of its last use.
  A cache hit updates this time only when the time is older than 1 day.
  AIHC does not use the access time of the file system, because it is not reliable.

### Procedure

1. Keep all actions that a root names.
2. Add the other actions, the most recent first, until the cache size is at the limit.
   The size of an action is the sum of its blobs.
   A blob that two actions share counts one time.
3. Keep each blob that a kept action names.
4. Remove the other actions, and then the other blobs.
   Do not remove a file that is newer than the grace period.

If the roots alone are larger than the limit, the collector keeps them and shows a warning.

A blob with more than one hard link is in a build root.
The collector does not count its size, because a removal does not release the space.
A cloned blob shares its blocks with a build root.
Thus the size that the collector shows is a maximum.

### When the collector runs

There is no server process.
A build starts the collector after the build ends, in a separate process, when one of these conditions is true:

- The builds added more than 10% of the size limit since the last collection.
- The last collection was more than 24 hours ago.

The collector takes `gc.lock` without a wait.
If a different process has the lock, the collector stops.

### Remote caches

| Backend | Collection |
| --- | --- |
| `ssh://` | The remote `aihc cache serve --stdio` collects its own cache. It has no roots. It uses only the time of last use. |
| `https://` | The server collects. For example, `bazel-remote` removes the least recently used entries. |
| `s3://`, R2 | AIHC writes to a prefix for each month, for example `gen/2026-12/`. It reads the current and the previous prefix. A hit in the previous prefix is copied to the current prefix. A lifecycle rule removes prefixes that are older than 60 days. |

Rule 1 makes an action without its blobs safe in all backends.

## Configuration

The configuration file is `~/.config/aihc/cache.toml`.

```toml
[local]
path = "~/.cache/aihc/cas"
max-size = "10GiB"
grace-period = "1h"

[[remote]]
url = "s3://aihc-cache/team"   # also r2://, https://, ssh://, file://
write = false                  # read-only: only CI writes

[[remote]]
url = "ssh://build-host/var/cache/aihc"
write = true
```

| Environment variable | Effect |
| --- | --- |
| `AIHC_CACHE=off` | Do not use the shared cache. |
| `AIHC_CACHE_READONLY=1` | Do not write to a remote cache. |
| `AIHC_CACHE_DIR=DIR` | Use `DIR` as the local cache root. |

For S3 and R2, AIHC reads the usual `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, and `AWS_ENDPOINT_URL` variables.
For SSH, AIHC uses the `ssh` command, so it uses your SSH configuration and keys.

## Commands

| Command | Effect |
| --- | --- |
| `aihc cache stats` | Show the size, the roots, and the hits and misses of recent builds. |
| `aihc cache gc` | Collect now. |
| `aihc cache gc --max-size 5GiB` | Collect to a different size limit. |
| `aihc cache gc --keep-compilers 2` | Also remove the actions of all compilers except the 2 most recent. |
| `aihc cache gc --dry-run` | Show what the collector removes, and remove nothing. |
| `aihc cache serve --stdio` | Serve the cache on standard input and output. The `ssh://` backend uses this command. |

## Limits

- A remote cache that all users can write to is not safe.
  One user can put incorrect artifacts in the build of a different user.
  Let only CI write to a shared remote cache.
- A Template Haskell splice that calls `runIO` can read a file or the environment.
  These inputs are not in the key.
  AIHC does not put a unit with such a splice in the cache.
  A file from `addDependentFile` goes into the key.
- A local package that is not a core library gets a store entry from its plan only.
  An edit does not make a new entry.
  The shared cache must use the source digests for these packages too.
- Two machines can make different bytes from the same inputs.
  The build is still correct.
  But the units that import such a unit do not find their keys.
  The `build/reproducible` test protects against this.

## Implementation order

1. The local cache at unit level, with clones, hard links, and copies.
   Also roots, the grace period, the update of blob times, and the removal of a bad action.
2. The two-step backend key and the package manifest.
3. `aihc cache stats`, `aihc cache gc`, and the start of the collector after a build.
4. The remote backends: HTTP, then S3 and R2, then SSH.
5. Read the artifacts directly from `blobs/`, without files in `.aihc-target`.
