(in-package :recurse.vert)

(progn
  @export
  (defclass tiled-scene (game-scene)
    ((tiled-map :initarg :tiled-map
                :initform (error ":tiled-map required")
                :reader tiled-map
                :documentation "Path to tiled map file.")
     ;; set defaults for scene width and height, which will be resized when map is read
     (width :initform 1 :accessor width)
     (height :initform 1 :accessor height))
    (:documentation "A scene which reads from tiled json files to initialize itself."))
  (export 'tiled-map)
  (export 'tile-size))

(defmethod initialize-instance :after ((tiled-scene tiled-scene) &rest args)
  (declare (ignore args))
  (unless (null (slot-value tiled-scene 'tiled-map))
    (let ((t0 (ticks)))
      (read-tiled-file tiled-scene)
      (log:info "read tiled file in ~Ams" (- (ticks) t0)))
    (with-slots (spatial-partition) tiled-scene
      (let ((t0 (ticks))
            (new-partition (make-instance 'quadtree
                                          :initial-size (vector2
                                                         (* 2.0 (width tiled-scene))
                                                         (* 2.0 (height tiled-scene))))))
        ;; map size likely changed. Easiest to just use a new spatial partition
        (do-spatial-partition (object spatial-partition :static-iteration-p t)
          (start-tracking new-partition object))
        (partition-clear spatial-partition)
        (setf spatial-partition new-partition)
        (log:info "rebuilt partition in ~Ams" (- (ticks) t0))))))

(progn
  @export
  (defstruct tileset
    "Internal representation of a tiled tileset file"
    (image-source (error ":image-source required"):type string)
    (columns (error ":columns required"):type integer)
    (tile-width (error ":tile-width required"):type integer)
    (tile-height (error ":tile-height required"):type integer)
    (tile-objects ; hash TILE-ID -> Objects json
     (make-hash-table :test #'equalp)
     :type hash-table)
    (tile-properties ; hash TILE-ID -> (hash :prop-name -> "prop-val")
     (make-hash-table :test #'equalp)
     :type hash-table))
  (export '(tileset-image-source
            tileset-columns
            tileset-tile-width
            tileset-tile-height
            tileset-tile-objects
            tileset-tile-properties)))

@export
(defun tileset-source-row-col (tileset tile-id)
  "Return (values source-row source-col) for TILE-ID in TILESET"
  (floor tile-id (tileset-columns tileset)))

(progn
  @export
  (defstruct (tiled-object (:constructor %make-tiled-object))
    "An object from a tiled object layer"
    (props nil :type list))
  (export 'tiled-object-props)

  @export
  (defun make-tiled-object (&key props)
    (when (assoc :gid props)
      ;; Orthogonal tile objects use a bottom-left anchor, unlike rectangles.
      ;; Convert to Vert's top-left anchor without changing their height.
      (setf (cdr (assoc :y props))
            (- (cdr (assoc :y props))
               (cdr (assoc :height props)))))
    (%make-tiled-object :props props)))

@export
(defgeneric on-map-read (tiled-scene tiled-map-path map-num-cols map-num-rows map-tile-width map-tile-height)
  (:documentation "Invoked when a tiled tile is read. Implementers will resize TILED-SCENE to have enough space to fit the map."))


@export
(defgeneric on-tile-read (tiled-scene layer-json tileset tile-number tile-map-col tile-map-row tile-source-col tile-source-row source-tile-id)
  (:documentation "Invoked when a tiled tile is read. Implementers will add the appropriate game-object to TILED-SCENE."))

@export
(defgeneric on-object-read (tiled-scene object)
  (:documentation "Invoked when an object is read from a tiled object layer. Implementers will add the object to the tiled scene in the best game-specific way."))

@export
(defun read-tiled-file (tiled-scene)
  (declare (tiled-scene tiled-scene))
  (labels ((tilemap-name-to-key (name)
             (alexandria:make-keyword (string-upcase name)))
           (json-val (json key)
             (cdr (assoc key json)))
           (unsupported (path description)
             (error "Error reading ~A: unsupported Tiled ~A." path description))
           (normalize-properties (json path)
             ;; Keep the alist API used by game callbacks, not the wire format.
             (let ((properties (assoc :properties json)))
               (when properties
                 (setf (cdr properties)
                       (loop :for property :in (cdr properties)
                             :for name = (and (consp property)
                                              (consp (car property))
                                              (json-val property :name))
                             :do (unless (and (stringp name)
                                              (assoc :value property))
                                   (unsupported path "properties (expected name/type/value records)"))
                             :collect (cons (tilemap-name-to-key name)
                                            (json-val property :value))))))
             json)
           (check-gid (gid path)
             ;; Tiled's four high bits encode flips/rotations, not tile indices.
             (unless (typep gid '(integer 0 #x0fffffff))
               (unsupported path "GID (expected an unflipped, nonnegative tile ID)")))
           (normalize-object (object path)
             (when (assoc :template object)
               (unsupported path "object templates"))
             (when (assoc :gid object)
               (check-gid (json-val object :gid) path))
             (normalize-properties object path))
           (check-zero-fields (json keys path)
             (dolist (key keys)
               (when (and (assoc key json)
                          (not (and (numberp (json-val json key))
                                    (zerop (json-val json key)))))
                 (unsupported path key))))
           (read-tileset (tileset-path)
             (with-open-file (tileset-stream tileset-path)
               (let* ((json (json:decode-json tileset-stream))
                      (image (json-val json :image))
                      (columns (json-val json :columns))
                      (tile-properties (make-hash-table :test #'equalp))
                      (tile-objects (make-hash-table :test #'equalp))
                      (tile-ids (make-hash-table)))
                 (when (assoc :tileproperties json)
                   (unsupported tileset-path "legacy tileproperties"))
                 (unless (and (stringp image) (typep columns '(integer 1 *)))
                   (unsupported tileset-path "image-collection tilesets (expected a spritesheet)"))
                 (check-zero-fields json '(:margin :spacing) tileset-path)
                 (check-zero-fields (json-val json :tileoffset) '(:x :y) tileset-path)
                 (unless (member (json-val json :objectalignment)
                                 '(nil "unspecified" "bottomleft") :test #'equal)
                   (unsupported tileset-path "tile-object alignment (expected bottomleft)"))
                 (dolist (tile-json (json-val json :tiles))
                   (let ((tile-id (and (consp tile-json)
                                       (consp (car tile-json))
                                       (json-val tile-json :id))))
                     (unless (typep tile-id '(integer 0 *))
                       (unsupported tileset-path "tiles (expected records with explicit IDs)"))
                     (when (gethash tile-id tile-ids)
                       (error "Error reading ~A: duplicate tile ID ~A." tileset-path tile-id))
                     (setf (gethash tile-id tile-ids) t)
                     (when (or (assoc :animation tile-json) (assoc :image tile-json))
                       (unsupported tileset-path "animated or per-tile images"))
                     (normalize-properties tile-json tileset-path)
                     (let ((properties (json-val tile-json :properties))
                           (objects (json-val (json-val tile-json :objectgroup) :objects)))
                       (when properties
                         (let ((property-hash (make-hash-table :test #'equalp)))
                           (dolist (property properties)
                             (setf (gethash (car property) property-hash) (cdr property)))
                           (setf (gethash tile-id tile-properties) property-hash)))
                       (when objects
                         ;; Collision geometry remains tile-local: no tile-object
                         ;; y-anchor correction is applied to these raw records.
                         (dolist (object objects)
                           (normalize-object object tileset-path))
                         (setf (gethash tile-id tile-objects)
                               (make-array (length objects)
                                           :initial-contents objects
                                           :fill-pointer (length objects)
                                           :adjustable t))))))
                 (make-tileset :image-source
                               (namestring (merge-pathnames image tileset-path))
                               :columns columns
                               :tile-width (json-val json :tilewidth)
                               :tile-height (json-val json :tileheight)
                               :tile-objects tile-objects
                               :tile-properties tile-properties))))
           (tileset-for-tile (tile-number tilesets-cache path)
             "Return TILESET and its greatest FIRSTGID not exceeding TILE-NUMBER."
             (loop :with active-gid = nil
                   :for tileset-gid :being :the hash-keys :of tilesets-cache
                   :when (and (<= tileset-gid tile-number)
                              (or (null active-gid) (> tileset-gid active-gid)))
                     :do (setf active-gid tileset-gid)
                   :finally
                      (unless active-gid
                        (error "Error reading ~A: no tileset for GID ~A." path tile-number))
                      (return (values (gethash active-gid tilesets-cache) active-gid)))))
    (with-slots ((tiled-map-path tiled-map)) tiled-scene
      (let ((json:*json-identifier-name-to-lisp* #'identity)
            (json:*identifier-name-to-key* #'tilemap-name-to-key))
        (with-open-file (stream tiled-map-path)
          (let* ((json (json:decode-json stream))
                 (map-num-cols (json-val json :width))
                 (map-num-rows (json-val json :height))
                 (map-tile-width (json-val json :tilewidth))
                 (map-tile-height (json-val json :tileheight))
                 (tilesets (make-hash-table :test #'equalp)))
            (unless (equal "orthogonal" (json-val json :orientation))
              (unsupported tiled-map-path "orientation (expected orthogonal)"))
            (unless (equal "right-down" (json-val json :renderorder))
              (unsupported tiled-map-path "render order (expected right-down)"))
            (unless (member (json-val json :infinite) '(nil :false))
              (unsupported tiled-map-path "infinite maps"))
            (on-map-read tiled-scene tiled-map-path map-num-cols map-num-rows
                         map-tile-width map-tile-height)
            (dolist (tileset-json (json-val json :tilesets))
              (let ((source (json-val tileset-json :source))
                    (firstgid (json-val tileset-json :firstgid)))
                (unless (stringp source)
                  (unsupported tiled-map-path "embedded tilesets (expected external JSON)"))
                (unless (typep firstgid '(integer 1 #x0fffffff))
                  (error "Error reading ~A: invalid tileset firstgid ~A."
                         tiled-map-path firstgid))
                (when (gethash firstgid tilesets)
                  (error "Error reading ~A: duplicate tileset firstgid ~A."
                         tiled-map-path firstgid))
                (setf (gethash firstgid tilesets)
                      (read-tileset (merge-pathnames source tiled-map-path)))))
            (dolist (layer-json (json-val json :layers))
              (normalize-properties layer-json tiled-map-path)
              (check-zero-fields layer-json '(:x :y :offsetx :offsety) tiled-map-path)
              (cond
                ((equal "tilelayer" (json-val layer-json :type))
                 (when (or (assoc :chunks layer-json)
                           (assoc :encoding layer-json)
                           (assoc :compression layer-json))
                   (unsupported tiled-map-path "chunked or encoded tile data"))
                 (let ((data (json-val layer-json :data)))
                   (unless (and (listp data)
                                (eql map-num-cols (json-val layer-json :width))
                                (eql map-num-rows (json-val layer-json :height))
                                (= (length data) (* map-num-cols map-num-rows)))
                     (unsupported tiled-map-path "tile data (expected a map-sized numeric array)"))
                   (loop :for tile-number :in data :for i :from 0 :do
                     (check-gid tile-number tiled-map-path)
                     (unless (zerop tile-number)
                       (multiple-value-bind (tileset gid)
                           (tileset-for-tile tile-number tilesets tiled-map-path)
                         (multiple-value-bind (map-row map-col) (floor i map-num-cols)
                           (let ((source-tile-id (- tile-number gid)))
                             (multiple-value-bind (source-row source-col)
                                 (tileset-source-row-col tileset source-tile-id)
                               ;; Preserve the established positional callback API:
                               ;; local ID, map col/row, source ID, source col/row.
                               (on-tile-read tiled-scene layer-json tileset
                                             source-tile-id map-col map-row
                                             source-tile-id source-col source-row)))))))))
                ((equal "objectgroup" (json-val layer-json :type))
                 (dolist (object-json (json-val layer-json :objects))
                   (on-object-read tiled-scene
                                   (make-tiled-object
                                    :props (normalize-object object-json tiled-map-path)))))
                (t
                 (unsupported tiled-map-path
                              (format nil "layer type ~S" (json-val layer-json :type))))))
            (values)))))))
