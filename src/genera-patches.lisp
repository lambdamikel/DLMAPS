;;; -*- Mode: Lisp; Syntax: Ansi-Common-Lisp; Package: CLIM-USER; Base: 10 -*-
;;;
;;; Work-arounds for Genera 8.3 and its CLIM 2.0 (CLIM 66), loaded first by
;;; dlmaps-genera-sysdcl.lisp.  They come from the Genera port of VISCO
;;; (github.com/lambdamikel/VISCO), whose map viewer is a cousin of this one.

(in-package clim-user)

;;; Genera 8.3's ANSI Common Lisp has no LAMBDA macro: the form (lambda (x) ...)
;;; is a call of the undefined function FUTURE-COMMON-LISP:LAMBDA (only the old
;;; LISP:LAMBDA has one).  Give CL:LAMBDA the macro ANSI Common Lisp defines.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (macro-function 'future-common-lisp:lambda)
    (setf (macro-function 'future-common-lisp:lambda)
	  #'(lambda (form env)
	      (declare (ignore env))
	      (list 'function form)))))

;;; When a window is closed while the pointer is over it, CLIM's event
;;; dispatcher keeps receiving pointer-exit events for its top-level sheet,
;;; whose port is gone, and fails in PYREX:PORT-DISPATCH-OVERRIDE with NIL
;;; every time the pointer moves.  Drop events for such sheets.

(defmethod dispatch-event :around ((sheet top-level-sheet) event)
  (declare (ignore event))
  (when (ignore-errors (port sheet))
    (call-next-method)))

;;; Genera has fonts for some sizes of each family and face only, and signals an
;;; error for the others.  Give every missing style the font of the nearest size
;;; that has one.

(defun complete-genera-text-style-mappings (port)
  (let ((sizes '(:tiny :very-small :small :normal :large :very-large :huge)))
    (flet ((font (family face size)
             (ignore-errors
               (text-style-mapping port (make-text-style family face size)))))
      (dolist (family '(:fix :serif :sans-serif))
        (dolist (face '(:roman :bold :italic (:bold :italic)))
          (dolist (size sizes)
            (unless (font family face size)
              (let* ((i (position size sizes))
                     (nearest
                      (loop for d from 1 below (length sizes)
                            thereis (or (and (>= (- i d) 0)
                                             (font family face (nth (- i d) sizes)))
                                        (and (< (+ i d) (length sizes))
                                             (font family face (nth (+ i d) sizes)))))))
                (when nearest
                  (setf (text-style-mapping port (make-text-style family face size))
                        nearest))))))))))

;;; Genera's GRAPHICS:DRAW-ELLIPTICAL-RING fails on some small ellipses (a trap
;;; in GRAPHICS::DRAW-BARE-SLICE: an index beyond a 5-element array).  The query
;;; result thumbnails scale x and y differently, so their circles are drawn as
;;; such ellipses.  When Genera's routine fails, draw the ellipse as a polygon.

(defun draw-ellipse-as-polygon (medium center-x center-y
				radius-1-dx radius-1-dy radius-2-dx radius-2-dy
				start-angle end-angle filled)
  (let* ((start (or start-angle 0))
	 (end (or end-angle (* 2 pi)))
	 (n 24)
	 (coordinates
	   (loop for i from 0 to n
		 for angle = (+ start (* (- end start) (/ i n)))
		 for cos = (cos angle)
		 for sin = (sin angle)
		 collect (+ center-x (* cos radius-1-dx) (* sin radius-2-dx))
		 collect (+ center-y (* cos radius-1-dy) (* sin radius-2-dy)))))
    (when (and start-angle filled)          ; a pie slice
      (setq coordinates (list* center-x center-y coordinates)))
    (medium-draw-polygon* medium coordinates (or filled (null start-angle)) filled)))

(defmethod medium-draw-ellipse* :around ((medium genera-clim::genera-medium)
					 center-x center-y
					 radius-1-dx radius-1-dy radius-2-dx radius-2-dy
					 start-angle end-angle filled)
  (handler-case (call-next-method)
    (error ()
      (draw-ellipse-as-polygon medium center-x center-y
			       radius-1-dx radius-1-dy radius-2-dx radius-2-dy
			       start-angle end-angle filled))))

;;; DRAW-PIXMAP* draws nothing on Genera's CLIM port.  Copy the pixmap to the
;;; stream's medium instead, clipped to the viewport (Genera's bitmaps can be
;;; larger than asked for).  The copy is not in the output history, so remember
;;; the pixmap of each pane: GENERA-REPAINT-PIXMAP puts it back after a repaint.

(defvar *genera-pane-pixmaps* (make-hash-table :test 'eq))

(defun genera-draw-pixmap (stream pixmap x y)
  (setf (gethash stream *genera-pane-pixmaps*) (list pixmap x y))
  (multiple-value-bind (width height)
      (bounding-rectangle-size (window-viewport stream))
    (copy-from-pixmap pixmap 0 0
		      (min (pixmap-width pixmap) (round width))
		      (min (pixmap-height pixmap) (round height))
		      (sheet-medium stream) x y)))

;;; Call this after the normal repaint of PANE, which clears REGION and replays
;;; the output history there.  The pixmap goes in with XOR: what the history
;;; drew with flipping ink (the map range marker) stays inverted over it, as
;;; when the pixmap was drawn first.

(defun genera-repaint-pixmap (pane region)
  (let ((entry (gethash pane *genera-pane-pixmaps*))
	(medium (sheet-medium pane)))
    (when (and entry (genera-clim::medium-drawing-possible medium))
      (destructuring-bind (pixmap x y) entry
	(multiple-value-bind (vw vh) (bounding-rectangle-size (window-viewport pane))
	  (let ((clip (region-intersection
			region
			(make-bounding-rectangle
			  x y
			  (+ x (min (pixmap-width pixmap) (round vw)))
			  (+ y (min (pixmap-height pixmap) (round vh)))))))
	    (unless (eq clip +nowhere+)
	      (with-bounding-rectangle* (left top right bottom) clip
		(let ((left (floor left)) (top (floor top))
		      (right (ceiling right)) (bottom (ceiling bottom)))
		  (multiple-value-bind (dx dy)
		      (transform-position (sheet-device-transformation pane) left top)
		    (tv:bitblt-from-sheet-to-sheet
		      tv:alu-xor (- right left) (- bottom top)
		      (slot-value pixmap 'genera-clim::pixmap) (- left x) (- top y)
		      (genera-clim::medium-drawable medium) (round dx) (round dy))))))))))))

;;; On a black-and-white screen Genera's CLIM draws coloured and grey ink as a
;;; stipple, which makes text dotted and unreadable.  Draw text in such an ink
;;; solid: black, or white for very light colours.  Lines and areas keep their
;;; stipples.

(defun genera-monochrome-p (medium)
  (not (slot-value (port medium) 'genera-clim::color-p)))

(defun genera-solid-text-ink (ink)
  (multiple-value-bind (r g b) (color-rgb ink)
    (if (< (+ (* 0.3 r) (* 0.59 g) (* 0.11 b)) 0.85) +black+ +white+)))

(defmethod medium-draw-text* :around ((medium genera-clim::genera-medium)
				      string-or-char x y start end
				      align-x align-y towards-x towards-y transform-glyphs)
  (declare (ignore string-or-char x y start end
		   align-x align-y towards-x towards-y transform-glyphs))
  (let ((ink (medium-ink medium)))
    (if (and (colorp ink)
	     (not (eq ink +black+))
	     (not (eq ink +white+))
	     ;; CLIM's gray for disabled menu items: there the stipple is meant
	     (not (and (boundp 'clim-internals::*command-table-menu-gray*)
		       (eq ink (symbol-value 'clim-internals::*command-table-menu-gray*))))
	     (genera-monochrome-p medium))
	(progn
	  (setf (medium-ink medium) (genera-solid-text-ink ink))
	  (unwind-protect (call-next-method)
	    (setf (medium-ink medium) ink)))
	(call-next-method))))
