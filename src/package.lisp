(defpackage perceptual-hashes
  (:use #:cl)
  (:local-nicknames (#:sera #:serapeum)
                    (#:alex #:alexandria)
                    (#:fftw #:cl-fftw/single))
  (:export #:ahash
           #:dhash
           #:phash
           #:with-phash-plan
           #:hamming-distance))
