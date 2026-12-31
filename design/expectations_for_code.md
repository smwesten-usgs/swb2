# Expectations for code and environment

Preferences for coding style, read by LLM tools and human contributors.

## For any Python

* use the local mamba 'py313' environment for development; do not propose to pip install anything into the base environment.
* need to generate complete documentation using Google-style docstrings for all significant functions and classes
* use Python's pathlib over other pathing solutions in Python
* use type hints always
* prefer Python fstrings to enable more concise and readable string formatting

## For any code, regardless of language

* prefer 'DRY' coding; move repeated code to generic modules when possible
* aim for consistent naming of objects between code bits
* prefer simple and explicit to clever and compact, always
* prefer longer, more expressive variable names to short, possibly confusing names
* shorter names are probably OK in a local (function) scope if they are simple indexes or similar
* generate clear tests for all significant functions
* prefer working in small, easily (human) digestible steps to complicated multistep approaches

## For Fortran code

* need to generate complete documentation using Doxygen comments (`!>` and `!!`) for any functions, subroutines, or modules, following the style already used in `src`:

```fortran
!> @brief One-line summary of what the routine does.
!!
!! Longer description, including the source of any equation, for example
!! "Equation 72, FAO-56, p 199".
!!
!! @param[in] wind_speed_meters_per_sec 2-m wind speed, in meters per second.
!! @param[in] plant_height_meters Plant height, in meters.
!! @return Maximum basal crop coefficient, dimensionless.
pure elemental function example_function(wind_speed_meters_per_sec, plant_height_meters) result(kcb_max)
```

## Commit messages

* use Conventional Commits (see `CONTRIBUTING.md`)
* from 2027-01-01, any commit made or assisted by an LLM tool ends with the trailer `LLM-Assisted: <tool> <version>`, for example `LLM-Assisted: Kiro CLI 3.14.0`; get the Kiro CLI version with `kiro-cli --version`
* put the purpose of the LLM assistance in the commit body, not in the trailer
* never list an LLM tool as an author or co-author (no `Co-Authored-By` trailer)
* the trailer is the last paragraph of the message, after a blank line
* see `LLM_USE.md` for the full disclosure and for the command that lists LLM-assisted commits

## CLI interaction

* user prefers to run compilation steps by hand; please provide brief build hints if needed.
