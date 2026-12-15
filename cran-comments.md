## Submission

This is a new release (1.1.0). It fixes the current installation ERROR on
the r-devel-linux-x86_64-debian-gcc, r-devel-linux-x86_64-fedora-clang and
r-devel-linux-x86_64-fedora-gcc flavors: units 1.1-0 no longer accepts unit
names containing spaces in `install_unit()`, so the "NTU" unit registered
in `.onLoad()` is now named `Nephelometric_Turbidity_Unit`
(see https://github.com/r-quantities/units/issues/456).

The release also includes new features and bug fixes, listed in NEWS.md.

## Test environments

* local macOS (aarch64-apple-darwin23), R 4.6.0
* GitHub Actions: macOS (release), Windows (release),
  Ubuntu (devel, release, oldrel-1), Ubuntu (devel) with the development
  version of units
* win-builder (devel)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Downstream dependencies

There are no downstream dependencies.