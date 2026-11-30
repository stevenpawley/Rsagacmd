# Apply crayon styling to text when crayon is available and color is supported

crayon is in Suggests, so this falls back to the unstyled text when
crayon is not installed or when color output is not supported (e.g.
during \`R CMD check\`, where output is not a terminal), keeping
messages clean on CRAN.

## Usage

``` r
crayon_style(x, ...)
```

## Arguments

- x:

  character, the text to style.

- ...:

  character, crayon style names such as \`"bold"\` or \`"red"\`.

## Value

character, the styled or plain text.
