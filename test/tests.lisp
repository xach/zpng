;;; Tests for zpng.

(in-package #:zpng-test)

(defun octets (length)
  (make-array length :element-type '(unsigned-byte 8)))

(defun png-octets (function)
  "Call FUNCTION with an octet output stream, and return what it wrote."
  (uiop:with-temporary-file (:stream stream :pathname file
                             :element-type '(unsigned-byte 8)
                             :direction :io)
    (funcall function stream)
    (finish-output stream)
    (file-position stream 0)
    (let ((result (octets (file-length stream))))
      (read-sequence result stream)
      result)))

(defun uint32 (octets i)
  (logior (ash (aref octets i) 24) (ash (aref octets (+ i 1)) 16)
          (ash (aref octets (+ i 2)) 8) (aref octets (+ i 3))))

(defun parse-png (octets)
  "Return the chunk types in OCTETS, its IHDR width, height, bit depth
and color type, and the pixel data with the filter octets removed."
  (assert (equalp (subseq octets 0 8) #(137 80 78 71 13 10 26 10)))
  (let ((i 8) (types '()) (idat '()) ihdr)
    (loop while (< i (length octets))
          do (let* ((length (uint32 octets i))
                    (type (map 'string #'code-char (subseq octets (+ i 4) (+ i 8))))
                    (data (subseq octets (+ i 8) (+ i 8 length))))
               (push type types)
               (cond ((string= type "IHDR") (setf ihdr data))
                     ((string= type "IDAT") (push data idat)))
               (incf i (+ length 12))))
    (let* ((width (uint32 ihdr 0))
           (height (uint32 ihdr 4))
           (color-type (aref ihdr 9))
           (samples (ecase color-type (0 1) (2 3) (4 2) (6 4)))
           (raw (chipz:decompress nil 'chipz:zlib
                                  (coerce (apply #'concatenate 'vector (nreverse idat))
                                          '(simple-array (unsigned-byte 8) (*)))))
           (stride (* width samples))
           (pixels (octets (* height stride))))
      (assert (= (length raw) (* height (1+ stride))))
      (dotimes (row height)
        (assert (zerop (aref raw (* row (1+ stride)))))
        (replace pixels raw :start1 (* row stride)
                            :start2 (1+ (* row (1+ stride)))
                            :end2 (* (1+ row) (1+ stride))))
      (values (remove-duplicates (nreverse types) :test #'string= :from-end t)
              width height (aref ihdr 8) color-type pixels))))

(defun fill-pattern (vector)
  (dotimes (i (length vector) vector)
    (setf (aref vector i) (mod (* i 7) 256))))

(define-test in-memory-png
  (loop for (color-type code) in '((:grayscale 0) (:truecolor 2)
                                   (:grayscale-alpha 4) (:truecolor-alpha 6))
        do (let ((png (make-instance 'zpng:png :width 13 :height 7
                                               :color-type color-type)))
             (fill-pattern (zpng:image-data png))
             (multiple-value-bind (types width height depth type pixels)
                 (parse-png (png-octets (lambda (s) (zpng:write-png-stream png s))))
               (is equal '("IHDR" "IDAT" "IEND") types)
               (is = 13 width)
               (is = 7 height)
               (is = 8 depth)
               (is = code type)
               (is equalp (zpng:image-data png) pixels)))))

(define-test streamed-png
  (let* ((png (make-instance 'zpng:streamed-png :width 5 :height 3
                                                :color-type :grayscale))
         (expected (fill-pattern (octets 15))))
    (multiple-value-bind (types width height depth type pixels)
        (parse-png (png-octets (lambda (s)
                                 (zpng:start-png png s)
                                 (dotimes (row 3)
                                   (zpng:write-row expected png
                                                   :start (* row 5)
                                                   :end (* (1+ row) 5)))
                                 (zpng:finish-png png))))
      (declare (ignore types width height depth type))
      (is equalp expected pixels))))

(define-test pixels-left-in-row
  (let* ((png (make-instance 'zpng:pixel-streamed-png :width 4 :height 2
                                                      :color-type :truecolor))
         (counts '()))
    (multiple-value-bind (types width height depth type pixels)
        (parse-png (png-octets (lambda (s)
                                 (zpng:start-png png s)
                                 (dotimes (i 8)
                                   (push (zpng:pixels-left-in-row png) counts)
                                   (zpng:write-pixel (list i (* i 2) (* i 3)) png))
                                 (zpng:finish-png png))))
      (declare (ignore types width height depth type))
      (is equal '(4 3 2 1 4 3 2 1) (reverse counts))
      (is equalp #(0 0 0 1 2 3 2 4 6 3 6 9 4 8 12 5 10 15 6 12 18 7 14 21)
          pixels))))

(define-test unsupported-options
  (dolist (class '(zpng:png zpng:streamed-png zpng:pixel-streamed-png))
    (dolist (bpp '(1 2 4 16))
      (fail (make-instance class :width 2 :height 2 :bpp bpp)
          'zpng:unsupported-option))
    (fail (make-instance class :width 2 :height 2 :color-type :indexed-color)
        'zpng:unsupported-option)
    (fail (make-instance class :width 2 :height 2 :color-type :rainbow)
        'zpng:unsupported-option)
    (finish (make-instance class :width 2 :height 2 :bpp 8
                                 :color-type :truecolor-alpha)))
  (let ((condition (handler-case (make-instance 'zpng:png :width 1 :height 1 :bpp 16)
                     (zpng:unsupported-option (c) c))))
    (is eq :bpp (zpng:unsupported-option-option condition))
    (is eql 16 (zpng:unsupported-option-value condition))
    (is equal '(8) (zpng:unsupported-option-supported condition))))
