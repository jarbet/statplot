# Create a basic table using tinytable

Wrapper around tinytable functions to create a simple, clean table with
a bold header row and optional column-level rounding control.

## Usage

``` r
table_basic(
  d,
  digits = NULL,
  replace_missing = "",
  commas_large_numbers = TRUE,
  use_column_labels = TRUE
)
```

## Arguments

- d:

  data.frame. Dataset to display as a table.

- digits:

  numeric or list. Rounding specification for columns:

  - If a single numeric value, applied to all numeric columns.

  - If a numeric vector, must have length equal to the number of columns
    in `d`. Non-numeric columns ignore their corresponding value.
    Providing a vector with any other length will raise an error.

  - If a list, a named list mapping column names to number of digits
    (e.g., `list(age = 0, salary = 2)`). Unnamed or missing columns keep
    their original precision.

- replace_missing:

  character(1). String to replace missing values with. Default is empty
  string ("").

- commas_large_numbers:

  logical(1). If TRUE (default), format numeric values with commas for
  thousands (e.g., 1,234.56). If FALSE, no comma formatting.

- use_column_labels:

  logical(1). If TRUE, use the `label` attribute of columns if
  available, otherwise use column names. Passed to
  `tinytable::tt(colnames = ...)`.

## Value

A tinytable object

## Examples

``` r
df <- data.frame(
  name = c("Alice", "Bob", NA),
  age = c(25.5, 30.2, 35.8),
  salary = c(50000.123, 60000.456, NA)
)

# Round specific columns by name
table_basic(df, digits = list(age = 1, salary = 0))

    
      // The table is complete without scripts. Only adapt rules to live theme changes.
      if (window.TinyTableRules) {
        window.TinyTableRules.tables.add("tinytable_3fgmycdw7r3d94ornvkp");
        window.addEventListener("load", window.TinyTableRules.watch, { once: true });
      }
    

    #tinytable_3fgmycdw7r3d94ornvkp td.tinytable_css_1, #tinytable_3fgmycdw7r3d94ornvkp th.tinytable_css_1 {  position: relative; --border-bottom: 1; --border-left: 0; --border-right: 0; --border-top: 0; --line-color-bottom: var(--tt-line-color); --line-color-left: var(--tt-line-color); --line-color-right: var(--tt-line-color); --line-color-top: var(--tt-line-color); --line-width-bottom: 0.08em; --line-width-left: 0.1em; --line-width-right: 0.1em; --line-width-top: 0.1em; --line-type-bottom: solid; --line-type-left: solid; --line-type-right: solid; --line-type-top: solid; --trim-bottom-left: 0%; --trim-bottom-right: 0%; --trim-left-bottom: 0%; --trim-left-top: 0%; --trim-right-bottom: 0%; --trim-right-top: 0%; --trim-top-left: 0%; --trim-top-right: 0%;  }
    #tinytable_3fgmycdw7r3d94ornvkp td.tinytable_css_2, #tinytable_3fgmycdw7r3d94ornvkp th.tinytable_css_2 {  position: relative; --border-bottom: 1; --border-left: 0; --border-right: 0; --border-top: 1; --line-color-bottom: var(--tt-line-color); --line-color-left: var(--tt-line-color); --line-color-right: var(--tt-line-color); --line-color-top: var(--tt-line-color); --line-width-bottom: 0.05em; --line-width-left: 0.1em; --line-width-right: 0.1em; --line-width-top: 0.08em; --line-type-bottom: solid; --line-type-left: solid; --line-type-right: solid; --line-type-top: solid; --trim-bottom-left: 0%; --trim-bottom-right: 0%; --trim-left-bottom: 0%; --trim-left-top: 0%; --trim-right-bottom: 0%; --trim-right-top: 0%; --trim-top-left: 0%; --trim-top-right: 0%; ; font-weight: bold }
    

      

name
```
