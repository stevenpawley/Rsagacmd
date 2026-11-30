# Generates a syntactically-correct R name based on a SAGA-GIS identifier

SAGA-GIS identifiers sometimes cannot represent syntactically-correct
names in R because they start with numbers or have spaces. They are also
all in uppercase which is ugly to refer to in code. This function
creates an alternative/alias identifier.

## Usage

``` r
create_alias(identifier)
```

## Arguments

- identifier:

  A character with the identifier.

## Value

A character with a syntactically-correct alias.
