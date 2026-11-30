# Validate a user-supplied argument value against a parameter's constraints

Uses the \`minimum\`, \`maximum\` and \`constraints\` (available
choices) attributes parsed by \[parameter()\]. Only constraints that
were parsed reliably are enforced, so values are never rejected because
of parsing differences across SAGA-GIS versions.

## Usage

``` r
validate_parameter(param, arg_name, value)
```

## Arguments

- param:

  A \`parameter\` object.

- arg_name:

  character, the argument name used in error messages.

- value:

  the user-supplied value for the argument.

## Value

invisible NULL. Aborts with a clear message when the value violates a
constraint.
