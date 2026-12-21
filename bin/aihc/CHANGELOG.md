# Changelog for aihc

## 1.0.2

- Add the prototype command `aihc flatten`.
  It writes the library of a package as plain Haskell, after its preprocessors and its Template Haskell splices.
  The result is correct only for the target, the dependency versions, and the flags of the build.
- Do not increment the heap era when the eras are off.
  This corrects a crash of a GHC build of `aihc` without profiling.
- Shift an integer in the other direction for a negative amount.
- Remove the assertions at `-Os`, `-O1`, and `-O2`, as GHC does with `-O`.
- Read the assertion pragmas before CPP and give them to the splices.
- Store the documentation comments of each module.
  The repl command `:doc` and the Template Haskell function `getDoc` read them.
- Read an S3 build cache through a public URL without credentials.
- Give a splice package the library of its own package.
- Find the modules that a sub-library reexports with a different name.
- Keep an unsafe unlifted value out of a lazy position.
- Give fresh names to the lets that float out of a constructor.
- Give call-pattern copies to local functions that do not call themselves.
- Decrease the compile time of the FC passes and of the Template Haskell quote search.
- Use `aihc-resolve` 0.3.9 and `aihc-tc` 0.4.1.

## 1.0.1

- Give the local packages of the plan to the splice builds.
- Make the constructors that a derived `Lift` names public.
- Give dead heap memory back to the host before the link.
- Give the safepoints of a continuation frame entry their top frame.
- Decrease the fixed cost of a build with no change.
- Include the README in the package.
- Print the FC pass times of each module.
- Add program coverage with hpc files.
- Use `aihc-resolve` 0.3.8 and `aihc-tc` 0.4.0. Both are the same as in 1.0.0.

## 1.0.0

- First stable release of `aihc`.
- Use `aihc-resolve` 0.3.8 and `aihc-tc` 0.4.0.
