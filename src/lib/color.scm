;;; Functions for making, converting, and changing colors. A color is a name, such as `"red"`, an `rgb` value, or an `hsv` value.

;;; (color? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a valid color: a string containing a named color, an `rgb` value, or an `hsv` value.
;;; @category color, hsv, image, predicates, rgb, typecheck, color-func, find-colors, all-color-names
(define-export color? (js-var "color_colorQ"))

;;; (rgb-component? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a number between 0 and 255.
;;; @category color, image, predicates, rgb, typecheck, rgb-func, color-func, rgb?, rgb-distance
(define-export rgb-component? (js-var "color_isRgbComponent"))

;;; (rgba-component? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is an integer between 0 and 255.
;;; @category color, image, predicates, rgb, typecheck, rgb-func, color-func, rgb-component?
(define-export rgba-component? (js-var "color_isRgbaComponent"))

;;; (rgb? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a rgb value.
;;; @category color, image, predicates, rgb, typecheck, rgb-func, color-func, rgb-component?, rgb-distance
(define-export rgb? (js-var "color_isRgb"))

;;; (rgb r g b & a) -> rgb?
;;;  r : rgb-component?
;;;  g : rgb-component?
;;;  b : rgb-component?
;;;  a : rgb-component?
;;;   optional
;;; Returns an rgb value with the specified components.
;;; @category color, image, rgb, color-func, rgb?, rgb-component?, rgb-distance
(define-export rgb (js-var "color_rgb"))

;;; (rgb-red rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the red component of the rgb value.
;;; @category color, image, rgb, rgb-blue, rgb-green
(define-export rgb-red (js-var "color_rgbRed"))

;;; (rgb-green rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the green component of the rgb value.
;;; @category color, image, rgb, rgb-blue, rgb-red
(define-export rgb-green (js-var "color_rgbGreen"))

;;; (rgb-blue rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the blue component of the rgb value.
;;; @category color, image, rgb, rgb-green, rgb-red
(define-export rgb-blue (js-var "color_rgbBlue"))

;;; (rgb-alpha rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the alpha component of the rgb value.
;;; @category color, image, rgb, rgb-hue, rgb-pseudo-complement, rgb-saturation, rgb-value
(define-export rgb-alpha (js-var "color_rgbAlpha"))

;;; (rgb-distance rgb1 rgb2) -> number?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the Euclidean distance between the two rgb values.
;;; @category color, image, rgb, rgb-func, color-func, rgb?, rgb-component?
(define-export rgb-distance (js-var "color_rgbDistance"))

;;; (color-name? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a string naming a color.
;;; @category color, image, predicates, typecheck, color-func, all-color-names, find-colors
(define-export color-name? (js-var "color_isColorName"))

;;; (all-color-names) -> list?
;;; Returns a list of all valid color names. The names and values are CSS's.
;;; You may write a gray either way -- "grey" and "gray" are the same color --
;;; and this list gives the "gray" spellings, which is what Scamper answers
;;; with. CSS's dark and light prefixes are not consistent, and the pair you
;;; are likely to meet is "darkgray", which is lighter than "gray" rather than
;;; darker. For a gray that is darker than "gray", use "dimgray".
;;; @category color, constants, image, color-func, color?, find-colors, color-name?
(define-export all-color-names (js-var "color_allColorNames"))

;;; (find-colors color-name) -> list?
;;;  color-name : string?
;;; Returns a list of all color names that contain `color-name`, case-insensitive.
;;; Searching for "grey" finds the grays, listed under their "gray" spellings.
;;; @category image, color-func, color?, all-color-names, color-name?
(define-export find-colors (js-var "color_findColors"))

;;; (rgb->string rgb) -> string?
;;;  rgb : rgb?
;;; Returns the rgb value written as Scheme code, e.g., "(rgb 255 128 0 255)". A shape takes the rgb value itself as its color, not this string.
;;; @category color, image, rgb, color-name->rgb, hsv->rgb, rgb->hsv, hsv->string
(define-export rgb->string (js-var "color_rgbToString"))

;;; (color->string v) -> string?
;;;  v : color?
;;; Returns `v` as an rgb value written as Scheme code, e.g., "(rgb 255 0 0 255)" for "red".
;;; @category color, image, color-func, rgb->string, color->rgb, color->hex
(define-export color->string (js-var "color_colorToString"))

;;; (component->hex c) -> string?
;;;  c : rgb-component?
;;; Returns `c` as two hex digits, e.g., "0a" for 10. A fraction is rounded first.
;;; @category color, image, rgb, hex->component, rgb->hex
(define-export component->hex (js-var "color_componentToHex"))

;;; (hex->component hex) -> rgb-component?
;;;  hex : string?
;;;   two hex digits
;;; Returns the component that `hex` stands for, e.g., 10 for "0a".
;;; @category color, image, rgb, component->hex, hex->rgb
(define-export hex->component (js-var "color_hexToComponent"))

;;; (rgb->hex rgb) -> string?
;;;  rgb : rgb?
;;; Returns the red, green and blue components of the rgb value as six hex digits, e.g., "ff8000". The alpha component is ignored.
;;; @category color, image, rgb, hex->rgb, color->hex, component->hex
(define-export rgb->hex (js-var "color_rgbToHex"))

;;; (color->hex v) -> string?
;;;  v : color?
;;; Returns the red, green and blue components of `v` as six hex digits, e.g., "ff0000" for "red". The alpha component is ignored.
;;; @category color, image, color-func, rgb->hex, hex->rgb, color->string
(define-export color->hex (js-var "color_colorToHex"))

;;; (hex->rgb hex) -> rgb?
;;;  hex : string?
;;;   six hex digits, without a # in front
;;; Returns the rgb value that `hex` stands for, e.g., `(rgb 255 128 0)` for "ff8000".
;;; @category color, image, rgb, rgb->hex, color->hex, hex->component
(define-export hex->rgb (js-var "color_hexToRgb"))

;;; (hsv? v) -> boolean?
;;;  v : any
;;; Returns `#t` if and only if `v` is a hsv value.
;;; @category color, image, hsv, predicates, typecheck, hsv-func
(define-export hsv? (js-var "color_isHsv"))

;;; (hsv h s v & a) -> hsv?
;;;  h : number?
;;;   0 <= h <= 360
;;;  s : number?
;;;   0 <= s <= 100
;;;  v : number?
;;;   0 <= v <= 100
;;;  a : number?
;;;   0 <= a <= 255
;;; Returns a hsv value with the specified components.
;;; @category color, hsv, image, hsv?
(define-export hsv (js-var "color_hsv"))

;;; (hsv-hue hsv) -> number?
;;;  hsv : hsv?
;;; Returns the hue component of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-complement, hsv-saturation, hsv-value
(define-export hsv-hue (js-var "color_hsvHue"))

;;; (hsv-saturation hsv) -> number?
;;;  hsv : hsv?
;;; Returns the saturation component of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-hue, hsv-complement, hsv-value
(define-export hsv-saturation (js-var "color_hsvSaturation"))

;;; (hsv-value hsv) -> number?
;;;  hsv : hsv?
;;; Returns the value component of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-hue, hsv-complement, hsv-saturation
(define-export hsv-value (js-var "color_hsvValue"))

;;; (hsv-alpha hsv) -> number?
;;;  hsv : hsv?
;;; Returns the alpha component of the hsv value.
;;; @category color, hsv, image, hsv-hue, hsv-complement, hsv-saturation, hsv-value
(define-export hsv-alpha (js-var "color_hsvAlpha"))

;;; (hsv-complement hsv) -> hsv?
;;;  hsv : hsv?
;;; Returns the complement of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-hue, hsv-saturation, hsv-value
(define-export hsv-complement (js-var "color_hsvComplement"))

;;; (rgb-hue rgb) -> number?
;;;  rgb : rgb?
;;; Returns the hue component of the rgb value. A gray has no hue, so its result is 0.
;;; @category color, hsv, image, rgb, rgb-alpha, rgb-pseudo-complement, rgb-saturation, rgb-value
(define-export rgb-hue (js-var "color_rgbHue"))

;;; (rgb-saturation rgb) -> number?
;;;  rgb : rgb?
;;; Returns the saturation component of the rgb value.
;;; @category color, hsv, image, rgb, rgb-alpha, rgb-hue, rgb-pseudo-complement, rgb-value
(define-export rgb-saturation (js-var "color_rgbSaturation"))

;;; (rgb-value rgb) -> number?
;;;  rgb : rgb?
;;; Returns the value component of the rgb value.
;;; @category color, hsv, image, rgb, rgb-alpha, rgb-hue, rgb-pseudo-complement, rgb-saturation
(define-export rgb-value (js-var "color_rgbValue"))

;;; (rgb->hsv rgb) -> hsv?
;;;  rgb : rgb?
;;; Converts the rgb value to an hsv value.
;;; @category color, hsv, image, rgb, color-name->rgb, hsv->rgb, rgb->string
(define-export rgb->hsv (js-var "color_rgbToHsv"))

;;; (hsv->string hsv) -> string?
;;;  hsv : hsv?
;;; Returns the hsv value written as Scheme code, e.g., "(hsv 30 100 100 255)".
;;; @category color, hsv, image, rgb->hsv, hcv->rgb
(define-export hsv->string (js-var "color_hsvToString"))

;;; (color-name->rgb color-name) -> rgb?
;;;  color-name : string?
;;; Returns the rgb value of the color name. See `all-color-names` for which
;;; names exist and which are not shaded the way you would guess.
;;; @category color, image, rgb, hsv->rgb, rgb->hsv, rgb->string, all-color-names
(define-export color-name->rgb (js-var "color_colorNameToRgb"))

;;; (color->rgb v) -> rgb?
;;;  v : color?
;;; Returns `v` as an rgb value, whatever form it was given in. When `v` is a
;;; color name, see `all-color-names` for which names exist.
;;; @category color, image, rgb, color-func, rgb->color-name, describe-color, all-color-names
(define-export color->rgb (js-var "color_colorToRgb"))

;;; (color->hsv v) -> hsv?
;;;  v : color?
;;; Returns `v` as an hsv value, whatever form it was given in.
;;; @category color, hsv, image, color-func, color->rgb, rgb->hsv, color-hue, color-saturation, color-value
(define-export color->hsv
  (lambda (v) (if (hsv? v) v (rgb->hsv (color->rgb v)))))

;;; (color->list v) -> list?
;;;  v : color?
;;; Returns a list of the red, green, blue, and alpha components of `v`.
;;; @category color, image, color-func, color->rgb, color-red, color-green, color-blue, color-alpha
(define-export color->list (js-var "color_colorToList"))

;;; (color-red v) -> rgb-component?
;;;  v : color?
;;; Returns the red component of `v`.
;;; @category color, image, color-func, color->rgb, color-green, color-blue, color-alpha
(define-export color-red (js-var "color_colorRed"))

;;; (color-green v) -> rgb-component?
;;;  v : color?
;;; Returns the green component of `v`.
;;; @category color, image, color-func, color->rgb, color-red, color-blue, color-alpha
(define-export color-green (js-var "color_colorGreen"))

;;; (color-blue v) -> rgb-component?
;;;  v : color?
;;; Returns the blue component of `v`.
;;; @category color, image, color-func, color->rgb, color-red, color-green, color-alpha
(define-export color-blue (js-var "color_colorBlue"))

;;; (color-alpha v) -> rgb-component?
;;;  v : color?
;;; Returns the alpha component of `v`.
;;; @category color, image, color-func, color->rgb, color-red, color-green, color-blue
(define-export color-alpha (js-var "color_colorAlpha"))

;;; (color-hue v) -> number?
;;;  v : color?
;;; Returns the hue component of `v`. A gray that is not an `hsv` value has no hue, so its result is 0.
;;; @category color, hsv, image, color-func, color->hsv, color-saturation, color-value
(define-export color-hue
  (lambda (v) (if (hsv? v) (hsv-hue v) (rgb-hue (color->rgb v)))))

;;; (color-saturation v) -> number?
;;;  v : color?
;;; Returns the saturation component of `v`.
;;; @category color, hsv, image, color-func, color->hsv, color-hue, color-value
(define-export color-saturation
  (lambda (v) (if (hsv? v) (hsv-saturation v) (rgb-saturation (color->rgb v)))))

;;; (color-value v) -> number?
;;;  v : color?
;;; Returns the value component of `v`.
;;; @category color, hsv, image, color-func, color->hsv, color-hue, color-saturation
(define-export color-value
  (lambda (v) (if (hsv? v) (hsv-value v) (rgb-value (color->rgb v)))))

;;; (color-complement v) -> color?
;;;  v : color?
;;; Returns the complement of `v`: the color with the opposite hue. The complement of an hsv value is an hsv value, and that of any other color is an rgb value.
;;; @category color, hsv, image, color-func, hsv-complement, rgb-complement
(define-export color-complement
  (lambda (v) (if (hsv? v) (hsv-complement v) (rgb-complement (color->rgb v)))))

;;; (color-equal? v1 v2) -> boolean?
;;;  v1 : color?
;;;  v2 : color?
;;; Returns `#t` if and only if `v1` and `v2` are the same color, alpha component included, whatever form each was given in. So "red" equals `(rgb 255 0 0)`.
;;; @category color, image, predicates, color-func, color->rgb, equal?
(define-export color-equal? (js-var "color_colorEqualQ"))

;;; transparent: rgb?
;;; The color that shows nothing: black with an alpha component of 0.
;;; @category color, image, constants, rgb, rgb-alpha
(define-export transparent (js-var "color_transparentConst"))

;;; (rgb->color-name rgb) -> string?
;;;  rgb : rgb?
;;; Returns the name of the color closest to `rgb`. The alpha component is ignored, so only the hue is matched.
;;; @category color, image, rgb, color-func, color->color-name, describe-color
(define-export rgb->color-name (js-var "color_rgbToColorName"))

;;; (color->color-name v) -> string?
;;;  v : color?
;;; Returns the name of the color closest to `v`, or `v` itself when it already names one.
;;; @category color, image, color-func, rgb->color-name, describe-color
(define-export color->color-name (js-var "color_colorToColorName"))

;;; (describe-color v) -> string?
;;;  v : color?
;;; Returns `v` in words, e.g. "red", "semi-transparent blue", or "approximately red" when no name matches exactly. This is how a color reads in the description an image generates for itself.
;;; @category color, image, color-func, color->color-name, drawing-description
(define-export describe-color (js-var "color_describeColor"))

;;; (hsv->rgb hsv) -> rgb?
;;;  hsv : hsv?
;;; Converts the hsv value to an rgb value.
;;; @category color, hsv, image, rgb, color-name->rgb, rgb->hsv, rgb->string, hsv->string
(define-export hsv->rgb (js-var "color_hsvToRgb"))

;;; (rgb-darker rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a darker version of the rgb value.
;;; @category color, image, rgb, rgb-lighter
(define-export rgb-darker (js-var "color_rgbDarker"))

;;; (rgb-lighter rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a lighter version of the rgb value.
;;; @category color, image, rgb, rgb-lighter
(define-export rgb-lighter (js-var "color_rgbLighter"))

;;; (rgb-redder rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a redder version of the rgb value.
;;; @category color, image, rgb, rgb-bluer, rgb-greener
(define-export rgb-redder (js-var "color_rgbRedder"))

;;; (rgb-bluer rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a bluer version of the rgb value.
;;; @category color, image, rgb, rgb-greener, rgb-redder
(define-export rgb-bluer (js-var "color_rgbBluer"))

;;; (rgb-greener rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a greener version of the rgb value.
;;; @category color, image, rgb, rgb-bluer, rgb-redder
(define-export rgb-greener (js-var "color_rgbGreener"))

;;; (rgb-complement rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns the complement of the rgb value: the color with the opposite hue.
;;; @category color, image, rgb, hsv-complement, rgb-pseudo-complement
(define-export rgb-complement (js-var "color_rgbComplement"))

;;; (rgb-pseudo-complement rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a pseudo-complement of the rgb value.
;;; @category color, image, rgb, rgb-greyscale, rgb-phaseshift, rgb-rotate-components
(define-export rgb-pseudo-complement (js-var "color_rgbPseudoComplement"))

;;; (rgb-greyscale rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a greyscale version of the rgb value.
;;; @category color, image, rgb, rgb-phaseshift, rgb-rotate-components
(define-export rgb-greyscale (js-var "color_rgbGreyscale"))

;;; (rgb-phaseshift rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a phaseshifted version of the rgb value.
;;; @category color, image, rgb, rgb-greyscale, rgb-rotate-components
(define-export rgb-phaseshift (js-var "color_rgbPhaseshift"))

;;; (rgb-rotate-components rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a rotated version of the rgb value.
;;; @category color, image, rgb, rgb-greyscale, rgb-phaseshift
(define-export rgb-rotate-components (js-var "color_rgbRotateComponents"))

;;; (rgb-thin rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a thinner version of the rgb value.
;;; @category color, image, rgb, rgb-thicken
(define-export rgb-thin (js-var "color_rgbThin"))

;;; (rgb-thicken rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a thicker version of the rgb value.
;;; @category color, image, rgb, rgb-thin
(define-export rgb-thicken (js-var "color_rgbThicken"))

;;; (rgb-add rgb1 rgb2) -> rgb?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the sum of the two rgb values.
;;; @category color, image, rgb, rgb-subtract, rgb-average
(define-export rgb-add (js-var "color_rgbAdd"))

;;; (rgb-subtract rgb1 rgb2) -> rgb?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the difference of the two rgb values.
;;; @category color, image, rgb, rgb-add, rgb-average
(define-export rgb-subtract (js-var "color_rgbSubtract"))

;;; (rgb-average rgb1 rgb2) -> rgb?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the average of the two rgb values.
;;; @category color, image, rgb, rgb-add, rgb-subtract
(define-export rgb-average (js-var "color_rgbAverage"))
