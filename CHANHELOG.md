# Changelog

## Version 0.4.0

* Incompatible change: All hashes are now represented as 64-bit signed integer.
* Improvement: pHash was added which works by analyzing spectrum of an image.

## Version 0.3.1

* Incompatible change: `perceptual-hashes` system does not load any imago
  extensions as dependencies. You may want to load `imago/pngio`,
  `imago/jpeg-turbo` and/or `imago/libheif` manually or add these extensions as
  a dependency to your project.
