(in-package :recurse.vert)

(defclass %tiled-capture-scene (tiled-scene)
  ((map-read :accessor %captured-map)
   (tiles :accessor %captured-tiles)
   (objects :accessor %captured-objects)))

(defmethod on-map-read ((scene %tiled-capture-scene) path columns rows tile-width tile-height)
  (setf (%captured-map scene) (list path columns rows tile-width tile-height)))

(defmethod on-tile-read ((scene %tiled-capture-scene) layer tileset tile-number
                         map-col map-row source-id source-col source-row)
  (push (list layer tileset
              (list tile-number map-col map-row source-id source-col source-row))
        (%captured-tiles scene)))

(defmethod on-object-read ((scene %tiled-capture-scene) (object tiled-object))
  (push object (%captured-objects scene)))

(defun %tiled-fixture-path (name)
  (asdf:system-relative-pathname :vert
                                 (concatenate 'string "t/fixtures/tiled/" name)))

(defun %read-tiled-fixture (name)
  ;; Exercise the real file reader and callbacks without scene initialization,
  ;; resource loading, a game loop, or a GL context. Only these slots are used.
  (let ((scene (allocate-instance (find-class '%tiled-capture-scene))))
    (setf (slot-value scene 'tiled-map) (%tiled-fixture-path name)
          (%captured-map scene) nil
          (%captured-tiles scene) nil
          (%captured-objects scene) nil)
    (read-tiled-file scene)
    (setf (%captured-tiles scene) (nreverse (%captured-tiles scene))
          (%captured-objects scene) (nreverse (%captured-objects scene)))
    scene))

(defun %tiled-values (json &rest keys)
  (mapcar (lambda (key) (cdr (assoc key json))) keys))

(prove:deftest test-tiled-modern-objects
  (let* ((scene (%read-tiled-fixture "modern-map.json"))
         (objects (mapcar #'tiled-object-props (%captured-objects scene)))
         (rectangle (first objects))
         (tile-object (second objects))
         (properties (cdr (assoc :properties rectangle))))
    (prove:is (rest (%captured-map scene)) '(3 2 16 24)
              "Map dimensions and rectangular tile size reach the callback"
              :test #'equalp)
    (prove:is (mapcar (lambda (object) (%tiled-values object :id :name :type)) objects)
              '((41 "gate" "portal") (42 "banner" "decoration") (43 "" "marker"))
              "Object IDs, names, types, and source order survive decoding"
              :test #'equalp)
    (prove:is (%tiled-values rectangle :x :y :width :height :rotation)
              '(12.5 20 18 30 0)
              "Rectangle geometry retains its top-left anchor" :test #'equalp)
    (prove:is (%tiled-values tile-object :gid :x :y :width :height)
              '(107 48 48 16 24)
              "Tile objects retain GIDs and shift from bottom-left to top-left"
              :test #'equalp)
    (prove:is (%tiled-values properties :destination :z :123label)
              '("'(next-room :entry \"west\")" "(+ 2 3)" "\"kept verbatim\"")
              "Lisp-valued custom strings remain verbatim, with keyword keys"
              :test #'equalp)
    (prove:is (%tiled-values properties :count :speed :enabled)
              '(7 1.25 t)
              "Native integer, float, and boolean property values are not strings"
              :test #'equalp)
    (prove:is (cdr (assoc :caption (cdr (assoc :properties tile-object))))
              (format nil "\"line one~%line two\"")
              "Escaped quotes and newlines in gameplay source survive decoding")
    (prove:is (%tiled-values (third objects) :x :y :width :height :properties)
              '(1 2 0 0 nil)
              "Property-free objects keep zero dimensions" :test #'equalp)))

(prove:deftest test-tiled-modern-tiles
  (let* ((scene (%read-tiled-fixture "modern-map.json"))
         (tiles (%captured-tiles scene))
         (layer (first (first tiles)))
         (tileset (second (first tiles)))
         (properties (tileset-tile-properties tileset))
         (collisions (gethash 7 (tileset-tile-objects tileset)))
         (ledge (aref collisions 0))
         (slope (aref collisions 1)))
    (prove:is (mapcar #'third tiles)
              '((7 0 0 7 3 1) (2 2 0 2 2 0) (0 0 1 0 0 0)
                (0 1 1 0 0 0) (2 2 1 2 2 0))
              "Greatest firstgid wins even with unsorted tilesets; callback argument order is unchanged"
              :test #'equalp)
    (prove:is (mapcar (lambda (tile)
                       (file-namestring (tileset-image-source (second tile))))
                     tiles)
              '("sparse.png" "plain.png" "plain.png" "plain.png" "sparse.png")
              "GIDs select the correct external spritesheets" :test #'equalp)
    (prove:is (tileset-image-source tileset)
              (namestring (%tiled-fixture-path "sparse.png"))
              "Image paths resolve relative to the external tileset")
    (prove:is (list (tileset-columns tileset) (tileset-tile-width tileset)
                    (tileset-tile-height tileset))
              '(4 16 24) "Spritesheet dimensions remain available" :test #'equalp)
    (prove:is (%tiled-values layer :id :name) '(1 "Ground")
              "Layer metadata reaches the tile callback" :test #'equalp)
    (prove:is (%tiled-values (cdr (assoc :properties layer)) :z :label)
              '("-2" "\"understory\"")
              "Layer custom properties use Syn's alist contract" :test #'equalp)
    (prove:is (gethash :tile-reassigns (gethash 7 properties))
              "'(0.75 7 0.25 2)"
              "Tile gameplay source is preserved verbatim in the property hash")
    (prove:is (list (gethash :material (gethash 7 properties))
                    (gethash :material (gethash 2 properties))
                    (gethash 0 properties))
              '(":stone" ":grass" nil)
              "Sparse out-of-order tile IDs, not array positions, key properties"
              :test #'equalp)
    (prove:is (%tiled-values ledge :id :name :type :x :y :width :height)
              '(9 "ledge" "solid" 1 3 14 5)
              "Collision rectangles retain their identity and tile-local geometry"
              :test #'equalp)
    (prove:is (cdr (assoc :one-way (cdr (assoc :properties ledge)))) "t"
              "Collision object custom properties use the same normalized alists")
    (prove:is (mapcar (lambda (point) (%tiled-values point :x :y))
                     (cdr (assoc :polygon slope)))
              '((0 0) (12 0) (12 8))
              "Collision polygon points remain intact" :test #'equalp)
    (prove:is (%tiled-values slope :id :x :y) '(10 2 4)
              "Collision object order and local offsets remain intact" :test #'equalp)
    (prove:is (cdr (assoc :friction (cdr (assoc :properties slope)))) 0.5
              "Nested collision property values retain their JSON types")
    (prove:is (gethash 2 (tileset-tile-objects tileset)) nil
              "Collision records are attached only to their explicit tile ID")))

(prove:deftest test-tiled-unsupported-data
  (dolist (case '(("group-map.json" "layer type")
                  ("flipped-map.json" "unflipped")
                  ("encoded-map.json" "encoded tile data")))
    (destructuring-bind (file message) case
      (let ((failure (handler-case (progn (%read-tiled-fixture file) nil)
                       (error (condition) (princ-to-string condition)))))
        (prove:ok (and failure (search file failure) (search message failure))
                  (format nil "~A reports the unsupported feature and file, rather than dropping content (~A)"
                          file failure))))))
