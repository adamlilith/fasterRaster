---
name: 'R Standards'
description: 'Coding conventions for R'
applyTo: '**/.r'
---
# Project general coding standards

## Core conventions
- **Vectorization:** Always prefer vectorized operations over `for` loops or `lapply` where performance is a factor unless the code would be extremely long.
- **Debugging:** I use `print(NON)` often to force a breakpoint in the code. If you see this, it means the code is not meant to be run as is and is likely a work in progress or an example. But if you see this, please flag it so I can remove it before the code is finalized.
- **Quality:** I will check your code with another code-optimized LMM.

## Project management
- **File names:** Use snake_case for file names, and ensure they are descriptive of their contents (e.g., `spatialFolds.r`, `modelTraining.r`).

## Package preferences
- **Plotting:** Use base `R` `plot()` functions unless otherwise advised. Ensure all plots include informative labels (`labs()`) and consistent themes.
- **Reproducibility:** For examples with stochastic outputs (e.g., simulations), always set a seed using `set.seed()` at the beginning of the example.
- **Dependencies:** Use `library()` and not use `require()`. When calling functions from other packages use `package::function()` format. Do not use `import` or `importFrom`.
- **Attaching:** Do not use `attach()` or `with()` to avoid confusion with variable scopes.
- **Do-not-use packages:** Do not use the `dplyr` or other `tidyverse` packages.

## Package development
- **Documentation:** Use `roxygen2` syntax for all functions, including `@param`, `@returns`, and `@examples`.

## Naming Conventions
- **Case**: Use snake_case for component names, interfaces, and type aliases
- **Variables and Functions**: Use snake_case for variables, functions, and methods
- **Private Members**: Prefix private class members with a dot (.)
- **Constants**: Use snake_case for constants

## Style
- **Chaining:** Do not use the pipe (|) operator for chaining operations; instead, use nested function calls.
- **Strings:** Use double quotes (") for strings.
- **Indentation:** Use tabs for indentation.
- **Line Length:** Do not limit line length, but break down complex expressions into multiple lines for readability.
- **Argument Naming:** Do not rename arguments inside functions unless needed for execution.
- **Parentheses:** Put spaces before/after parentheses unless they are part of a function call like "function(x = x)".
- **Operators:** Use spaces around operators (e.g., =, +, -, *, /)
- **Logical Values:** Always spell out logical values (`TRUE`, `FALSE`) instead of using `T` and `F`.
- **Square brackets:** When subsetting and one of the indices is missing, use a blank space instead of leaving it empty (e.g., `x[ , 'columnName']` instead of `x[, 'column_name']`).
- **Subsetting data frames:** When subsetting data.frames, use `drop = FALSE` to ensure the output is not converted to a vector (e.g., `dataFrame[i, , drop = FALSE]`) unless the code needs this to work. This is not necessary for data.tables.

## Error Handling
- **Errors:** Use `stop()` for errors and include a message each time.

## Comments
- **Comments:** Use comments to explain the purpose of code blocks, especially if they are complex or non-obvious
- **Clarification:** Use comments to clarify the intent of code and explain the logic, especially if it may be misunderstood
- **Avoid Redundancy:** Avoid redundant comments that simply restate what the code does
- **Context:** Use comments to provide context for decisions made in the code, such as why a particular approach was chosen over another
- **TODOs:** Use comments to indicate areas of the code that need further work or improvement, using a consistent format (e.g., `TODO: description`)
