# Logo

Hexagonal sticker of `{itapop}`: Italy made of hexagonal tiles in the colours of
the Italian flag. Within each colour, brighter tiles have more residents in the
cities around them. Shades are ranks within each colour band, so they are
illustrative and not meant to be read as a map of population density.

## Files

- `logo.R` draws the logo and writes `logo-text.svg`, with the wordmark as text.
- `man/figures/logo.svg` is the same drawing with the wordmark converted to
  paths, so no font is needed to display it.
- `man/figures/logo.png` is the image shown in the README of the package.

## Rebuild

From the package root, with `{sf}`, `{maps}` and `{pkgload}` installed. The first
run downloads the 2026 population file if it is not in the cache.

```sh
Rscript data-raw/logo/logo.R
vectorcraft-cli convert data-raw/logo/logo-text.svg man/figures/logo.svg --outline-text --decimals 1
vectorcraft-cli convert man/figures/logo.svg man/figures/logo.png --height 556 --background transparent
```

`vectorcraft-cli` is part of VectorCraft (MIT or Apache-2.0), which includes the
JetBrains Mono font. Any other program that converts SVG text to paths can be used if
JetBrains Mono is installed.

## Sources and licences

| Element | Source | Licence |
|---|---|---|
| Outline of Italy | [Natural Earth](https://www.naturalearthdata.com) 1:50m, through `maps::map("world")` | Public domain |
| Population on 1 January 2026 | ISTAT, <https://demo.istat.it>, through `{itapop}`; aggregated and ranked | [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) |
| Coordinates of about 1,000 cities | `maps::world.cities`, read when the script runs and not redistributed | `{maps}` is GPL-2 |
| Wordmark | [JetBrains Mono](https://github.com/JetBrains/JetBrainsMono) Regular, thickened with an outline | [SIL Open Font License 1.1](https://openfontlicense.org) |
