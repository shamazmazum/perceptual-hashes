(in-package :perceptual-hashes)

(defconstant +thumb-size+ 8
  "The image will be resized to a small square with a side
  +thumb-size+ before a hash is calculated.")

;; Transform the hash to the signed representation, so that it can be stored in SQLite
(sera:-> unsigned->signed ((unsigned-byte 64))
         (values (signed-byte 64) &optional))
(defun unsigned->signed (n)
  (declare (optimize (speed 3)))
  (if (< n (ash 1 63)) n
      (- (1+ (logand (lognot n)
                     (1- (ash 1 64)))))))

(declaim (inline mean))
(defun mean (array)
  (let ((size (array-total-size array)))
    (/ (loop for i below size
             for x = (row-major-aref array i)
             sum x fixnum)
       (float size))))

(sera:-> ahash (imago:image) (values (signed-byte 64) &optional))
(defun ahash (image)
  "Return aHash (average hash) of an @c(image) of type
@c(imago:image). This algorithm is based on whenever a pixel is
brighter or darker than the average luminance of all pixels."
  (declare (optimize (speed 3)))
  (let* ((pixels (thumbnail image +thumb-size+))
         (mean (mean pixels))
         (size (array-total-size pixels)))
    (labels ((%go (acc n)
               (declare (type (unsigned-byte 64) acc))
               (if (= n size) acc
                   (%go (logior (ash acc 1)
                                (if (< (row-major-aref pixels n) mean) 0 1))
                        (1+ n)))))
      (unsigned->signed
       (%go 0 0)))))

(sera:-> dhash (imago:image) (values (signed-byte 64) &optional))
(defun dhash (image)
  "Return dHash (gradient hash) of an @c(image) of type
@c(imago:image). This algorithm is based on whenever a pixel is
brighter or darker than the neighbour pixels."
  (declare (optimize (speed 3)))
  (let ((pixels (thumbnail image (+ +thumb-size+ 1))))
    (labels ((%go (acc i j)
               (declare (type (unsigned-byte 64) acc))
               (cond
                 ((= i +thumb-size+) acc)
                 ((= j +thumb-size+) (%go acc (1+ i) 0))
                 (t
                  (let ((pixels-idx (array-row-major-index pixels i j)))
                    (%go
                     (logior
                      (ash acc 1)
                      (if (< (* (row-major-aref pixels pixels-idx) 2)
                             (+ (row-major-aref pixels (1+ pixels-idx))
                                (row-major-aref pixels (1+ (+ pixels-idx +thumb-size+)))))
                          0 1))
                     i (1+ j)))))))
    (unsigned->signed (%go 0 0 0)))))

(sera:-> hamming-distance ((signed-byte 64) (signed-byte 64))
         (values (integer 0 64) &optional))
(defun hamming-distance (n m)
  "Calculate Hamming distance between two hashes."
  (declare (optimize (speed 3)))
  (logcount
   (logand (logxor n m)
           (1- (ash 1 64)))))
