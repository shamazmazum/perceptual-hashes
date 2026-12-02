perceptual-hashes
===============
![CI](https://github.com/shamazmazum/perceptual-hashes/workflows/CI/badge.svg)

**perceptual-hashes** library computes perceptual hashes for images
(supported formats include formats supported by
[imago](https://github.com/tokenrove/imago) + jpeg). Perceptual hashes
are a measure of similarity between images.

Installation
------------
You can install **perceptual-hashes** via qlot.

Supported algorithms
--------------------
The following algorithms are supported:

* **aHash**: An algorithm based on whenever each pixel of an image is
  brighter or darker than the average luminance of all pixels (the most fast,
  poor quality).
* **dHash**: An algorithm based on whenever each pixel of an image is
  brighter or darker than its neighbours (fast enough, fair quality).
* **pHash**: An algorithm based on image spectrum analysis (the most robust).

You can find more information
[here](http://www.hackerfactor.com/blog/?/archives/529-Kind-of-Like-That.html).

Examples
--------

~~~~~
(defconstant +threshold+ 5
    "The distance between hashes can vary from 0 to (length hash) =
64. If it is small enough (<= ~5) the images are similar")

(defun images-similar-p (image1 image2)
    (let ((hash1 (perceptual-hashes:dhash image1))
          (hash2 (perceptual-hashes:dhash image2)))
        (< (perceptual-hashes:hamming-distance hash1 hash2)
           +threshold+)))
~~~~~
