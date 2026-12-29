;;;; map-generation.lisp -- Erzeugung natürlich wirkender Landschaften
;;;;
;;;; Benutzung:
;;;;
;;;;   (load "map-generation.lisp")
;;;;   (defparameter *map* (map-generation:generate-map 100 100 :seed 42))
;;;;   (map-generation:tile-kind   (aref *map* 10 20))  ; => z.B. :MEADOW
;;;;   (map-generation:tile-height (aref *map* 10 20))  ; => 0.0d0 .. 1.0d0
;;;;   (map-generation:print-map *map*)                 ; ASCII-Vorschau
;;;;
;;;; Ablauf (siehe GENERATE-MAP ganz unten):
;;;;
;;;;   1. Form: ein bis drei Kontinente und einige Inseln, ringsum Meer
;;;;   2. Höhenkarte: Gebirge und Ebenen auf dem Land, Tiefen im Meer
;;;;   3. Flüsse: ein Hauptstrom je Kontinent (teils mit Delta), dazu
;;;;      mittlere und kleine Flüsse; bei viel Wasser werden sie breiter
;;;;   4. Feuchtigkeit: eigenes Rauschen plus Zuschlag in Wassernähe
;;;;   5. Geländetyp aus Höhe und Feuchtigkeit
;;;;   6. Glätten: einzelne Ausreißerfelder entfernen
;;;;   7. Siedlungen: Städte und Dörfer an günstigen Stellen, vor allem an
;;;;      Flüssen, Mündungen und Küsten
;;;;
;;;; Reines ANSI Common Lisp, keine externen Bibliotheken.
;;;;
;;;; Konvention: Karten werden mit (aref karte x y) angesprochen, die
;;;; Dimensionen sind also (BREITE HÖHE). Intern wird ein Feld oft durch
;;;; eine einzige Zahl bezeichnet, seinen "Index" für ROW-MAJOR-AREF.
;;;; Damit lassen sich Felder bequem in Listen und Heaps ablegen.


(in-package :map-generation)


;;;; ------------------------------------------------------------------
;;;; Das Feld
;;;; ------------------------------------------------------------------

(defparameter *tile-kinds*
  '(:mountain :dense-wood :light-wood :swamp :water
    :hills :desert :stony-plain :meadow
    :city :village)
  "Alle möglichen Werte des Slots KIND.
Es sind Keywords, damit sie in jedem Package ohne Präfix vergleichbar sind.")

(defclass tile ()
  ((kind   :initarg :kind   :accessor tile-kind
           :documentation "Geländetyp, ein Symbol aus *TILE-KINDS*.")
   (height :initarg :height :accessor tile-height
           :documentation "Höhe als DOUBLE-FLOAT von 0 (tiefster Punkt) bis 1."))
  (:documentation "Ein einzelnes Feld der Landkarte."))

(defmethod print-object ((tile tile) stream)
  "Gibt TILE lesbar mit Art und Höhe aus."
  (print-unreadable-object (tile stream :type t)
    (format stream "~A ~,3F" (tile-kind tile) (tile-height tile))))


;;;; ------------------------------------------------------------------
;;;; Zufallszahlen
;;;; ------------------------------------------------------------------
;;;;
;;;; ANSI CL kennt keinen portablen Weg, RANDOM mit einer Zahl zu
;;;; initialisieren. Deshalb ein kleiner linearer Kongruenzgenerator:
;;;; gleicher Seed ergibt in jeder Lisp-Implementierung dieselbe Karte.

(defun make-rng (seed)
  "Liefert eine Funktion (N) -> ganze Zufallszahl im Bereich [0, N)."
  (let ((state (ldb (byte 64 0) seed)))
    (flet ((next ()
             (setf state (ldb (byte 64 0)
                              (+ (* state 6364136223846793005)
                                 1442695040888963407)))
             ;; Die oberen Bits eines LCG sind die besseren.
             (ash state -32)))
      ;; Ein paar Werte verwerfen, damit ähnliche Seeds auseinanderlaufen.
      (loop repeat 10 do (next))
      (lambda (n) (mod (next) n)))))


;;;; ------------------------------------------------------------------
;;;; Gradientenrauschen (Perlin)
;;;; ------------------------------------------------------------------
;;;;
;;;; Idee: An jedem ganzzahligen Gitterpunkt sitzt ein zufälliger
;;;; Richtungsvektor. Dazwischen wird weich interpoliert. Benachbarte
;;;; Punkte haben daher ähnliche Werte, anders als bei reinem Zufall.

(defparameter *gradients*
  (coerce (loop for k below 8
                for angle = (* k (/ pi 4))
                collect (cons (coerce (cos angle) 'double-float)
                              (coerce (sin angle) 'double-float)))
          'vector)
  "Acht Einheitsvektoren, gleichmäßig über den Kreis verteilt.")

(defun make-noise (rng)
  "Liefert eine Rauschfunktion (X Y) -> Wert, ungefähr in [-0.7, 0.7]."
  (let ((table (make-array 256)))
    ;; Zufällige Permutation der Zahlen 0..255 (Fisher-Yates).
    (dotimes (i 256) (setf (aref table i) i))
    (loop for i from 255 downto 1
          do (rotatef (aref table i) (aref table (funcall rng (1+ i)))))
    (labels ((corner (ix iy dx dy)
               ;; Skalarprodukt aus dem Gradienten des Gitterpunkts
               ;; (IX, IY) und dem Abstand (DX, DY) zu ihm. Die Tabelle
               ;; dient als Hashfunktion Gitterpunkt -> Gradient.
               (let* ((hash (aref table (mod (+ iy (aref table (mod ix 256)))
                                             256)))
                      (gradient (aref *gradients* (mod hash 8))))
                 (+ (* dx (car gradient)) (* dy (cdr gradient)))))
             (fade (s)
               ;; 6s^5 - 15s^4 + 10s^3: weicher Übergang ohne Knicke.
               (* s s s (+ 10 (* s (- (* s 6) 15)))))
             (lerp (s a b)
               (+ a (* s (- b a)))))
      (lambda (x y)
        (multiple-value-bind (ix fx) (floor x)
          (multiple-value-bind (iy fy) (floor y)
            (let ((u (fade fx))
                  (v (fade fy)))
              (lerp v
                    (lerp u
                          (corner ix iy fx fy)
                          (corner (1+ ix) iy (- fx 1) fy))
                    (lerp u
                          (corner ix (1+ iy) fx (- fy 1))
                          (corner (1+ ix) (1+ iy) (- fx 1) (- fy 1)))))))))))

(defun make-fractal-noise (rng wavelength octaves)
  "Überlagert OCTAVES Rauschfunktionen zu einer Funktion (X Y) -> Wert.
Die erste hat die angegebene WAVELENGTH (in Feldern) und liefert die
großen Formen. Jede weitere hat halbe Wellenlänge und halbe Stärke und
steuert feinere Details bei."
  (let ((layers
          (loop repeat octaves
                for length = (coerce wavelength 'double-float) then (/ length 2)
                for amplitude = 1d0 then (/ amplitude 2)
                ;; Perlin-Rauschen ist an Gitterpunkten immer 0. Ein
                ;; zufälliger Versatz je Oktave verhindert, dass diese
                ;; Punkte aller Oktaven aufeinanderfallen.
                collect (list (make-noise rng) length amplitude
                              (/ (funcall rng 100000) 1000d0)
                              (/ (funcall rng 100000) 1000d0)))))
    (lambda (x y)
      (loop for (noise length amplitude offset-x offset-y) in layers
            sum (* amplitude
                   (funcall noise
                            (+ offset-x (/ x length))
                            (+ offset-y (/ y length))))))))


;;;; ------------------------------------------------------------------
;;;; Hilfsfunktionen für Karten
;;;; ------------------------------------------------------------------

(defparameter *4-neighbours* '((1 0) (-1 0) (0 1) (0 -1)))

(defparameter *8-neighbours*
  '((1 0) (-1 0) (0 1) (0 -1) (1 1) (1 -1) (-1 1) (-1 -1)))

(defun neighbours (map index offsets)
  "Liste der Indizes aller Nachbarn von INDEX, die in der MAP liegen.
OFFSETS ist *4-NEIGHBOURS* oder *8-NEIGHBOURS*."
  (destructuring-bind (width height) (array-dimensions map)
    (multiple-value-bind (x y) (floor index height)
      (loop for (dx dy) in offsets
            for nx = (+ x dx)
            for ny = (+ y dy)
            when (and (< -1 nx width) (< -1 ny height))
              collect (array-row-major-index map nx ny)))))

(defun cell-position (map index)
  "Liste (X Y) zum Feld INDEX."
  (multiple-value-list (floor index (array-dimension map 1))))

(defun cell-distance (map a b)
  "Luftlinie zwischen den Feldern A und B."
  (let ((height (array-dimension map 1)))
    (multiple-value-bind (ax ay) (floor a height)
      (multiple-value-bind (bx by) (floor b height)
        (sqrt (coerce (+ (expt (- ax bx) 2) (expt (- ay by) 2))
                      'double-float))))))

(defun touches-p (mask index)
  "Wahr, wenn ein direkter Nachbar des Feldes INDEX in MASK gesetzt ist."
  (some (lambda (n) (row-major-aref mask n))
        (neighbours mask index *4-neighbours*)))

(defun border-p (map index)
  "Wahr, wenn das Feld INDEX am Kartenrand liegt."
  (< (length (neighbours map index *4-neighbours*)) 4))

(defun normalize (map)
  "Streckt die Werte der MAP (destruktiv) auf den Bereich 0 bis 1."
  (let* ((size (array-total-size map))
         (low  (loop for i below size minimize (row-major-aref map i)))
         (high (loop for i below size maximize (row-major-aref map i)))
         (range (- high low)))
    (dotimes (i size map)
      (setf (row-major-aref map i)
            (if (zerop range)           ; z.B. bei einer 1x1-Karte
                0d0
                (/ (- (row-major-aref map i) low) range))))))

(defun ranks (map indices)
  "Ordnet die Felder INDICES nach ihrem Wert in MAP.
Liefert ein Array, das für jedes dieser Felder seinen Rang von 0
\(kleinster Wert) bis knapp unter 1 (größter Wert) enthält.

Mit Rängen lassen sich Anteile direkt angeben: Rang >= 0.9 sind immer
genau die obersten 10 %, egal wie das Rauschen gerade ausgefallen ist.
Bei festen Schwellwerten bestünde manche Karte fast nur aus Gebirge."
  (let ((result (make-array (array-dimensions map) :initial-element 0d0))
        (count (length indices)))
    (loop for index in (sort (copy-list indices) #'<
                             :key (lambda (i) (row-major-aref map i)))
          for position from 0
          do (setf (row-major-aref result index)
                   (/ (coerce position 'double-float) count)))
    result))

(defun all-indices (map)
  "Liste aller Feldindizes der MAP."
  (loop for i below (array-total-size map) collect i))

(defun distances-to (mask)
  "Abstand jedes Feldes zum nächsten in MASK gesetzten Feld, in Schritten.
Breitensuche, die von allen gesetzten Feldern gleichzeitig ausgeht.
Ist in MASK nichts gesetzt, bleiben alle Einträge NIL."
  (let ((distances (make-array (array-dimensions mask)
                               :initial-element nil))
        (frontier (remove-if-not (lambda (i) (row-major-aref mask i))
                                 (all-indices mask))))
    (dolist (i frontier)
      (setf (row-major-aref distances i) 0))
    ;; FRONTIER enthält jeweils alle Felder mit gleichem Abstand.
    (loop for distance from 1
          while frontier
          do (let ((next '()))
               (dolist (i frontier)
                 (dolist (n (neighbours mask i *4-neighbours*))
                   (unless (row-major-aref distances n)
                     (setf (row-major-aref distances n) distance)
                     (push n next))))
               (setf frontier next)))
    distances))


;;;; ------------------------------------------------------------------
;;;; Schritt 1: Kontinente und Inseln
;;;; ------------------------------------------------------------------
;;;;
;;;; Zuerst entsteht nur die Form, die "Shape-Map". Ihre Werte sind
;;;; vorzeichenbehaftet: größer 0 bedeutet Land, sonst Wasser.
;;;; Die eigentliche Höhe wird erst in Schritt 2 daraus berechnet.

(defparameter *sea-level* 0.3d0
  "Höhe des Meeresspiegels. Meer und Seen liegen darunter, Land darüber.")

(defun choose-continents (rng width height)
  "Lost aus, wie viele Kontinente die Karte bekommt.
Ab 100x100 Feldern: 20 % einer, 45 % zwei, 35 % drei. Auf kleineren
Karten bleibt es bei einem, sonst wären die Landmassen nur Inseln."
  (if (< (min width height) 100)
      1
      (let ((dice (funcall rng 100)))
        (cond ((< dice 20) 1)
              ((< dice 65) 2)
              (t 3)))))

(defun continent-centers (rng count)
  "Liste von COUNT Kontinenten, jeweils als (X Y RADIUS).
Die Koordinaten sind relativ: 0 ist die Kartenmitte, -1 und 1 der Rand.
Mehrere Kontinente verteilen sich in zufälliger Drehung gleichmäßig auf
einem Kreis um die Mitte. Die Radien schwanken, damit sie verschieden
groß werden."
  (if (= count 1)
      (list (list 0d0 0d0 1d0))
      (loop with turn = (funcall rng 360)
            for k below count
            ;; Bis zu 15 Grad Abweichung von der regelmäßigen Anordnung.
            for degrees = (+ turn (* k (/ 360 count)) (- (funcall rng 31) 15))
            for angle = (* degrees (/ pi 180))
            collect (list (* 0.52d0 (coerce (cos angle) 'double-float))
                          (* 0.52d0 (coerce (sin angle) 'double-float))
                          (+ 0.55d0 (/ (funcall rng 200) 1000d0))))))

(defun make-shape-map (rng width height feature-size sea-fraction continents)
  "Erzeugt die Form von CONTINENTS Kontinenten.
Rauschen sorgt für eine unregelmäßige Küste, ein zum Rand hin wachsender
Abzug dafür, dass die Karte ringsum von Meer umgeben ist. Zwischen zwei
Kontinenten verläuft eine Meeresstraße."
  (let* ((centers (continent-centers rng continents))
         (coast (make-fractal-noise rng feature-size 4))
         ;; "Domain warping": zwei weitere Rauschfunktionen verschieben
         ;; die Koordinaten. Das ergibt Buchten und Halbinseln.
         (warp-x (make-fractal-noise rng feature-size 2))
         (warp-y (make-fractal-noise rng feature-size 2))
         (strength (* 0.4d0 feature-size))
         (map (make-array (list width height))))
    (dotimes (x width)
      (dotimes (y height)
        (let* (;; Verschobene Koordinaten
               (wx (+ x (* strength (funcall warp-x x y))))
               (wy (+ y (* strength (funcall warp-y x y))))
               ;; Position relativ zur Mitte, am Rand jeweils -1 bzw. 1.
               (rx (- (/ (* 2d0 (+ x 0.5d0)) width) 1))
               (ry (- (/ (* 2d0 (+ y 0.5d0)) height) 1))
               (edge (max (abs rx) (abs ry)))
               ;; Abstände zu den Kontinenten in Vielfachen von deren
               ;; Radius, der nächste zuerst. Bei mehreren Kontinenten
               ;; zählt die verschobene Position, damit die Meeresstraße
               ;; geschwungen statt schnurgerade verläuft.
               (distances
                 (sort (loop with single = (= continents 1)
                             with px = (if single rx (- (/ (* 2d0 wx) width) 1))
                             with py = (if single ry (- (/ (* 2d0 wy) height) 1))
                             for (cx cy radius) in centers
                             collect (/ (sqrt (+ (expt (- px cx) 2)
                                                 (expt (- py cy) 2)))
                                        radius))
                       #'<))
               (nearest (first distances))
               (second (second distances)))
          (setf (aref map x y)
                (- (* 1.1d0 (funcall coast wx wy))
                   ;; Sanfter Abfall von der Mitte nach außen ...
                   (* nearest nearest)
                   ;; ... und ein steiler auf den äußersten 15 %.
                   (* 10 (max 0d0 (- edge 0.85d0)))
                   ;; Meeresstraße: Wo zwei Kontinente fast gleich weit
                   ;; entfernt sind, wird das Gelände stark abgesenkt.
                   (if second
                       (* 12 (max 0d0 (- 0.25d0 (- second nearest))))
                       0))))))
    ;; Den Nullpunkt so legen, dass der gewünschte Wasseranteil entsteht.
    (let* ((size (array-total-size map))
           (sorted (sort (loop for i below size collect (row-major-aref map i))
                         #'<))
           (level (nth (min (1- size) (floor (* sea-fraction size))) sorted)))
      (dotimes (i size map)
        (setf (row-major-aref map i)
              (if (border-p map i)
                  ;; Der Rand ist in jedem Fall Meer.
                  (min -0.01d0 (- (row-major-aref map i) level))
                  (- (row-major-aref map i) level)))))))

(defun land-mask (shape-map)
  "Array mit T für jedes Landfeld der SHAPE-MAP."
  (let ((mask (make-array (array-dimensions shape-map))))
    (dotimes (i (array-total-size mask) mask)
      (setf (row-major-aref mask i) (plusp (row-major-aref shape-map i))))))

(defun add-islands (rng shape-map count)
  "Hebt bis zu COUNT runde, verrauschte Inseln aus dem Meer (destruktiv).
Jede Insel hält Abstand zu Kartenrand und vorhandenem Land. Findet sich
kein Platz, wird sie kleiner versucht und notfalls weggelassen."
  (destructuring-bind (width height) (array-dimensions shape-map)
    (let ((coast (make-fractal-noise rng 5 2)))
      (loop repeat count
            do (loop
                 with distances = (distances-to (land-mask shape-map))
                 for radius downfrom (+ 2 (funcall rng 4)) to 2
                 ;; Alle Felder, um die herum genug freies Meer liegt.
                 for places = (loop for i below (array-total-size shape-map)
                                    for (x y) = (cell-position shape-map i)
                                    for distance = (row-major-aref distances i)
                                    when (and (or (null distance)
                                                  (> distance (* 1.5 (+ radius 2))))
                                              (< radius x (- width radius 1))
                                              (< radius y (- height radius 1)))
                                      collect i)
                 when places
                   do (let ((center (nth (funcall rng (length places)) places)))
                        (raise-island shape-map center radius coast)
                        (return)))))
    shape-map))

(defun raise-island (shape-map center radius coast)
  "Hebt rund um das Feld CENTER eine Insel an. COAST verrauscht ihr Ufer."
  (dotimes (i (array-total-size shape-map))
    (let ((distance (/ (cell-distance shape-map i center) radius)))
      (when (<= distance 1)
        (destructuring-bind (x y) (cell-position shape-map i)
          (setf (row-major-aref shape-map i)
                (max (row-major-aref shape-map i)
                     ;; Die Mitte ist immer Land, das Ufer unregelmäßig.
                     (* 0.4d0 (- 1.05d0 (* distance distance)
                                 (* distance
                                    (abs (funcall coast x y))))))))))))

(defun components (mask)
  "Zerlegt die T-Felder von MASK in zusammenhängende Gebiete.
Liefert eine Liste von Indexlisten, das größte Gebiet zuerst."
  (let ((visited (make-array (array-dimensions mask) :initial-element nil))
        (result '()))
    (dotimes (start (array-total-size mask))
      (when (and (row-major-aref mask start)
                 (not (row-major-aref visited start)))
        ;; Flood fill ab START.
        (let ((stack (list start))
              (cells '()))
          (setf (row-major-aref visited start) t)
          (loop while stack
                do (let ((i (pop stack)))
                     (push i cells)
                     (dolist (n (neighbours mask i *4-neighbours*))
                       (when (and (row-major-aref mask n)
                                  (not (row-major-aref visited n)))
                         (setf (row-major-aref visited n) t)
                         (push n stack)))))
          (push cells result))))
    (sort result #'> :key #'length)))


;;;; ------------------------------------------------------------------
;;;; Schritt 2: Höhenkarte
;;;; ------------------------------------------------------------------

(defun make-height-map (rng shape-map feature-size)
  "Berechnet aus der SHAPE-MAP Höhen von 0 bis 1.
Landfelder liegen über *SEA-LEVEL*, Wasserfelder darunter. Ein eigenes
Rauschen bestimmt, wo Gebirge stehen; sonst läge das höchste immer in
der Kartenmitte. Zur Küste hin läuft das Land flach aus."
  (destructuring-bind (width height) (array-dimensions shape-map)
    (let* ((noise (make-fractal-noise rng (* 0.75 feature-size) 4))
           (relief (make-array (list width height)))
           (result (make-array (list width height)))
           (size (array-total-size shape-map))
           (deepest (loop for i below size
                          minimize (row-major-aref shape-map i))))
      (dotimes (x width)
        (dotimes (y height)
          (setf (aref relief x y) (funcall noise x y))))
      (normalize relief)
      (dotimes (i size result)
        (let ((shape (row-major-aref shape-map i)))
          (setf (row-major-aref result i)
                (if (plusp shape)
                    (+ *sea-level*
                       (* (- 1 *sea-level*)
                          ;; Mindesthöhe, damit Land nie auf Meereshöhe
                          ;; liegt; der Rest wächst mit Relief und
                          ;; Abstand vom Ufer.
                          (+ 0.01d0
                             (* 0.99d0
                                (min 1d0 (/ shape 0.4d0))
                                (+ 0.1d0
                                   (* 0.9d0 (row-major-aref relief i)))))))
                    ;; 0.99: auch flachstes Wasser bleibt unter dem Spiegel.
                    (* *sea-level* 0.99d0
                       (if (zerop deepest) 1 (- 1 (/ shape deepest)))))))))))


;;;; ------------------------------------------------------------------
;;;; Schritt 3: Flüsse
;;;; ------------------------------------------------------------------
;;;;
;;;; a) Auf jedem Kontinent wird gezielt ein Hauptstrom gelegt: von
;;;;    einer hoch gelegenen Quelle zu einer weit entfernten Küste.
;;;;    Sein Tal wird ins Gelände gegraben.
;;;; b) Danach wird berechnet, wie das übrige Land entwässert.
;;;; c) Aus diesem Abflussnetz werden mittlere und kleine Flüsse
;;;;    ausgewählt. Sie münden ins Meer, in Seen oder in andere Flüsse.
;;;; d) Wo viel Wasser zusammenkommt, werden die Flüsse breiter.
;;;;
;;;; Ein Teil der Hauptströme bekommt außerdem gleich nach a) ein Delta.

;;; Zunächst ein binärer Heap als Prioritätswarteschlange. Einträge sind
;;; Paare (PRIORITÄT . INDEX), entnommen wird stets die kleinste
;;; Priorität. Die Kinder von Position p liegen bei 2p+1 und 2p+2.

(defun make-heap ()
  "Erzeugt einen leeren Heap, siehe HEAP-PUSH und HEAP-POP."
  (make-array 256 :adjustable t :fill-pointer 0))

(defun heap-push (heap priority index)
  "Fügt INDEX mit der angegebenen PRIORITY in den HEAP ein."
  (vector-push-extend (cons priority index) heap)
  ;; Den neuen Eintrag aufsteigen lassen, solange er kleiner ist
  ;; als sein Elternknoten.
  (loop with position = (1- (length heap))
        while (plusp position)
        do (let ((parent (floor (1- position) 2)))
             (when (<= (car (aref heap parent)) (car (aref heap position)))
               (return))
             (rotatef (aref heap parent) (aref heap position))
             (setf position parent))))

(defun heap-pop (heap)
  "Entfernt den kleinsten Eintrag und liefert ihn als (PRIORITÄT . INDEX)."
  (let ((top (aref heap 0))
        (last (vector-pop heap)))
    (when (plusp (length heap))
      ;; Das letzte Element an die Spitze setzen und absinken lassen.
      (setf (aref heap 0) last)
      (loop with position = 0
            do (let ((smallest position))
                 (loop for child from (+ 1 (* 2 position))
                         to (+ 2 (* 2 position))
                       when (and (< child (length heap))
                                 (< (car (aref heap child))
                                    (car (aref heap smallest))))
                         do (setf smallest child))
                 (when (= smallest position) (return))
                 (rotatef (aref heap position) (aref heap smallest))
                 (setf position smallest))))
    top))

;;; a) Hauptstrom

(defun coast-cells (cells water)
  "Diejenigen Felder aus CELLS, die an WATER grenzen."
  (remove-if-not (lambda (i) (touches-p water i)) cells))

(defun diameter (map cells)
  "Größte Luftlinie zwischen zwei Feldern der Liste CELLS."
  (loop for (a . rest) on cells
        maximize (loop for b in rest
                       maximize (cell-distance map a b))))

(defun cheapest-path (cost allowed start goal)
  "Billigster Weg von START nach GOAL über Felder aus ALLOWED (Dijkstra).
COST enthält die Kosten für das Betreten jedes Feldes. Liefert die Liste
der Felder einschließlich beider Enden, oder NIL, wenn es keinen Weg gibt."
  (let ((total (make-array (array-dimensions cost) :initial-element nil))
        (previous (make-array (array-dimensions cost) :initial-element nil))
        (heap (make-heap)))
    (setf (row-major-aref total start) 0)
    (heap-push heap 0 start)
    (loop while (plusp (length heap))
          do (destructuring-bind (so-far . index) (heap-pop heap)
               (when (= index goal)
                 ;; Den Weg vom Ziel aus zurückverfolgen.
                 (return (loop with path = '()
                               for i = goal then (row-major-aref previous i)
                               while i do (push i path)
                               finally (return path))))
               ;; Veraltete Einträge überspringen: Für dieses Feld wurde
               ;; inzwischen ein billigerer Weg gefunden.
               (when (= so-far (row-major-aref total index))
                 (dolist (n (neighbours cost index *4-neighbours*))
                   (when (row-major-aref allowed n)
                     (let ((new (+ so-far (row-major-aref cost n)))
                           (old (row-major-aref total n)))
                       (when (or (null old) (< new old))
                         (setf (row-major-aref total n) new
                               (row-major-aref previous n) index)
                         (heap-push heap new n))))))))))

(defun main-river (rng height-map water continent coast span)
  "Bestimmt den Verlauf des Hauptstroms als Liste Quelle -> Mündung.
CONTINENT ist die Liste seiner Landfelder, COAST die der Küstenfelder am
offenen Meer, SPAN sein Durchmesser."
  (let* ((inland (distances-to water))
         ;; Die Quelle ist das höchste Feld des Kontinents.
         (source (reduce (lambda (a b)
                           (if (> (row-major-aref height-map a)
                                  (row-major-aref height-map b))
                               a b))
                         continent))
         ;; Die Mündung liegt deutlich über einen halben Durchmesser
         ;; entfernt. Gibt es keine solche Küste, dann die fernste; die
         ;; ist nach der Dreiecksungleichung nie näher als die Hälfte.
         (far (remove-if (lambda (i)
                           (< (cell-distance height-map source i)
                              (* 0.58 span)))
                         coast))
         (mouth (if far
                    (nth (funcall rng (length far)) far)
                    (reduce (lambda (a b)
                              (if (> (cell-distance height-map source a)
                                     (cell-distance height-map source b))
                                  a b))
                            coast)))
         (meander (make-fractal-noise rng 9 2))
         (cost (make-array (array-dimensions height-map)))
         (allowed (make-array (array-dimensions height-map)
                              :initial-element nil)))
    (dolist (i continent)
      (destructuring-bind (x y) (cell-position height-map i)
        (setf (row-major-aref allowed i) t
              (row-major-aref cost i)
              (+ 1
                 ;; Das Rauschen macht manche Gegenden "teuer". Der Fluss
                 ;; umgeht sie und beginnt dadurch zu mäandern.
                 (* 8 (max 0 (+ 0.3d0 (funcall meander x y))))
                 (/ (funcall rng 1000) 1000d0)
                 ;; Lieber durch Täler als über Berge.
                 (* 4 (- (row-major-aref height-map i) *sea-level*))
                 ;; Nicht an der Küste entlang.
                 (/ 40d0 (expt (row-major-aref inland i) 2))))))
    (let ((path (cheapest-path cost allowed source mouth)))
      ;; Berührt der Fluss schon vorher Wasser, dann mündet er dort.
      (loop for i in path
            collect i
            until (touches-p water i)))))

(defun carve-valley (height-map water rivers path)
  "Gräbt das Tal des Flusses PATH in die HEIGHT-MAP (destruktiv).
Bereits in RIVERS eingetragene Flussbetten bleiben unverändert."
  ;; Flussbett: Jedes Feld liegt etwas tiefer als das vorige. Da stets
  ;; nur abgesenkt wird, folgt der Fluss sonst dem Gelände.
  (loop for (from to) on path
        while to
        do (setf (row-major-aref height-map to)
                 (min (row-major-aref height-map to)
                      (- (row-major-aref height-map from) 1d-7))))
  ;; Hänge: Mit jedem Schritt vom Fluss weg darf das Land um 0.04 höher
  ;; sein. Eine Breitensuche trägt diese Obergrenze nach außen.
  (let ((limit (make-array (array-dimensions height-map)
                           :initial-element nil))
        (frontier path))
    (dolist (i path)
      (setf (row-major-aref limit i) (row-major-aref height-map i)))
    (loop repeat 12
          do (let ((next '()))
               (dolist (i frontier)
                 (dolist (n (neighbours height-map i *4-neighbours*))
                   (unless (or (row-major-aref limit n)
                               (row-major-aref water n)
                               (row-major-aref rivers n))
                     (setf (row-major-aref limit n)
                           (+ (row-major-aref limit i) 0.04d0))
                     (setf (row-major-aref height-map n)
                           (min (row-major-aref height-map n)
                                (row-major-aref limit n)))
                     (push n next))))
               (setf frontier next)))))

;;; Delta

(defun delta-arm (rng height-map water rivers cells coast apex mouth side reach)
  "Sucht einen Mündungsarm, der am Feld APEX vom Hauptstrom abzweigt.
SIDE ist 1 oder -1 und bestimmt, auf welcher Seite des Hauptarms (von
APEX nach MOUTH) er liegt. REACH ist die Länge des Hauptarms in Feldern.
Liefert den Weg ohne APEX, oder NIL, wenn sich keiner findet."
  (destructuring-bind (ax ay) (cell-position height-map apex)
    (destructuring-bind (mx my) (cell-position height-map mouth)
      (flet ((on-side-p (i)
               ;; Das Vorzeichen des Kreuzprodukts verrät die Seite.
               (destructuring-bind (x y) (cell-position height-map i)
                 (plusp (* side (- (* (- mx ax) (- y ay))
                                   (* (- my ay) (- x ax))))))))
        (let ((cost (make-array (array-dimensions height-map)))
              (allowed (make-array (array-dimensions height-map)
                                   :initial-element nil))
              (targets (remove-if-not
                        (lambda (i)
                          (and (on-side-p i)
                               (<= 3 (cell-distance height-map mouth i)
                                   (+ reach 1))
                               (<= (cell-distance height-map apex i)
                                   (* 1.6 reach))))
                        coast)))
          (dolist (i cells)
            (when (and (<= (cell-distance height-map apex i) (* 2 reach))
                       (not (row-major-aref rivers i))
                       ;; Abstand zu den anderen Armen; nur direkt an
                       ;; der Abzweigung geht das natürlich nicht.
                       (or (<= (cell-distance height-map apex i) 1.5)
                           (not (touches-p rivers i))))
              (setf (row-major-aref allowed i) t
                    (row-major-aref cost i)
                    (+ 1 (/ (funcall rng 1000) 500d0)))))
          ;; Einige zufällige Ziele an der Küste durchprobieren.
          (loop repeat 8
                while targets
                do (let* ((target (nth (funcall rng (length targets)) targets))
                          (path (rest (cheapest-path cost allowed
                                                     apex target)))
                          ;; Wie beim Hauptstrom: Ende beim ersten Wasser.
                          (arm (loop for i in path
                                     collect i
                                     until (touches-p water i))))
                     (when (and (>= (length arm) 3)
                                (>= (cell-distance height-map mouth
                                                   (first (last arm)))
                                    3))
                       (return arm))
                     (setf targets (remove target targets)))))))))

(defun add-delta (rng height-map water rivers cells coast path span)
  "Fächert den Hauptstrom PATH vor der Mündung in bis zu drei Arme auf.
Trägt die neuen Arme in RIVERS ein und gräbt sie ins Gelände
\(destruktiv). Zwei Rückgabewerte:
  1. Liste der zusätzlichen Arme (NIL, wenn kein Platz war)
  2. das letzte Stück von PATH ab der Verzweigung, also der Hauptarm"
  (let* ((reach (max 5 (round (* 0.13 span))))
         (main-arm (last path (1+ reach)))
         (apex (first main-arm))
         (mouth (first (last path)))
         (arms '()))
    ;; Das Delta soll höchstens das letzte Drittel des Flusses einnehmen.
    (when (>= (length path) (* 3 reach))
      (dolist (side '(1 -1))
        (let ((arm (delta-arm rng height-map water rivers cells coast
                              apex mouth side reach)))
          (when arm
            (carve-valley height-map water rivers (cons apex arm))
            (dolist (i arm)
              (setf (row-major-aref rivers i) t))
            (push arm arms)))))
    (values arms main-arm)))

;;; b) Abflussnetz

(defun drainage (rng height-map water main-paths)
  "Bestimmt für jedes Landfeld, wohin sein Wasser abfließt.

Verfahren (\"priority flood\"): Man beginnt am Wasser und an den
Hauptströmen (MAIN-PATHS, Liste von Wegen flussabwärts, einschließlich
der Mündungsarme von Deltas) und arbeitet sich landeinwärts, immer am niedrigsten erreichbaren Feld
weiter. Wird ein Feld von einem anderen aus zum ersten Mal erreicht,
dann fließt sein Wasser zu diesem ab. Dadurch hat jedes Feld garantiert
einen Weg zum Wasser. Der naive Ansatz \"fließe zum tiefsten Nachbarn\"
bliebe in Senken stecken.

Zwei Rückgabewerte:
  1. Array mit dem Index des Abflussfeldes (NIL bei Wasser)
  2. Liste aller Felder in der Reihenfolge flussaufwärts -> flussabwärts"
  (let ((downstream (make-array (array-dimensions height-map)
                                :initial-element nil))
        (visited (make-array (array-dimensions height-map)
                             :initial-element nil))
        (heap (make-heap))
        (order '()))
    (flet ((start (i)
             (setf (row-major-aref visited i) t)
             (heap-push heap (row-major-aref height-map i) i)))
      (dotimes (i (array-total-size height-map))
        (when (row-major-aref water i) (start i)))
      ;; Die Hauptströme sind bereits festgelegt. Weil ihre Höhe streng
      ;; abnimmt, stimmt auch für sie die Reihenfolge in ORDER.
      (dolist (path main-paths)
        (loop for (from to) on path
              do (start from)
                 (setf (row-major-aref downstream from)
                       (or to
                           ;; Mündung: weiter in ein Wasserfeld daneben.
                           (find-if (lambda (n) (row-major-aref water n))
                                    (neighbours water from
                                                *4-neighbours*)))))))
    (loop while (plusp (length heap))
          do (destructuring-bind (level . index) (heap-pop heap)
               ;; PUSH dreht die Reihenfolge um: Am Ende stehen die
               ;; zuletzt erreichten Felder (Quellgebiete) vorne.
               (push index order)
               (dolist (n (neighbours height-map index *4-neighbours*))
                 (unless (row-major-aref visited n)
                   (setf (row-major-aref visited n) t
                         (row-major-aref downstream n) index)
                   ;; MAX füllt Senken gedanklich bis zum Überlauf auf.
                   ;; Der kleine Zufallszuschlag lässt die Flüsse auf
                   ;; gleichmäßigen Hängen nicht schnurgerade laufen.
                   (heap-push heap
                              (+ (max level (row-major-aref height-map n))
                                 (* 0.06d0 (/ (funcall rng 1000) 1000d0)))
                              n)))))
    (values downstream order)))

;;; c) Mittlere und kleine Flüsse

(defun course (downstream rivers water source)
  "Weg des Wassers ab SOURCE, bis es einen Fluss oder WATER erreicht."
  (loop for i = source then (row-major-aref downstream i)
        until (or (row-major-aref rivers i) (row-major-aref water i))
        collect i))

(defun free-course-p (path rivers water)
  "Wahr, wenn PATH erst an seiner Mündung andere Gewässer berührt.
Die letzten beiden Felder sind ausgenommen. So laufen Flüsse weder
direkt nebeneinander noch an der Küste entlang."
  (loop for i in (butlast path 2)
        never (or (touches-p rivers i) (touches-p water i))))

(defun add-rivers (rng height-map water rivers downstream count shortest longest)
  "Trägt bis zu COUNT Flüsse in RIVERS ein (destruktiv).
Ihre Länge liegt zwischen SHORTEST und LONGEST Feldern. Unter mehreren
zufälligen Kandidaten gewinnt jeweils die höchstgelegene Quelle.
Liefert die Liste der tatsächlichen Längen."
  (loop
    repeat count
    for best = nil
    do (let* ((spacing (distances-to rivers))
              (sources (coerce
                        (loop for i below (array-total-size water)
                              for distance = (row-major-aref spacing i)
                              ;; Quellen halten Abstand zu anderen Flüssen.
                              when (and (not (row-major-aref water i))
                                        (or (null distance) (>= distance 5)))
                                collect i)
                        'vector))
              (found 0))
         (when (plusp (length sources))
           (loop repeat 600
                 while (< found 8)
                 do (let* ((source (aref sources
                                         (funcall rng (length sources))))
                           (path (course downstream rivers water source)))
                      (when (and (<= shortest (length path) longest)
                                 (free-course-p path rivers water))
                        (incf found)
                        (when (or (null best)
                                  (> (row-major-aref height-map source)
                                     (row-major-aref height-map (first best))))
                          (setf best path)))))))
    while best
    do (dolist (i best)
         (setf (row-major-aref rivers i) t))
    collect (length best)))

(defun level-rivers (height-map rivers downstream order)
  "Senkt Flussbetten ab, wo ein Fluss sonst bergauf flösse (destruktiv).
Dank ORDER wird jedes Feld erst nach allen seinen Zuflüssen besucht."
  (dolist (i order)
    (let ((target (row-major-aref downstream i)))
      (when (and target
                 (row-major-aref rivers i)
                 (row-major-aref rivers target))
        (setf (row-major-aref height-map target)
              (min (row-major-aref height-map target)
                   (row-major-aref height-map i)))))))

;;; d) Breite

(defun flow-map (downstream order)
  "Wassermenge jedes Feldes, gemessen in Feldern Einzugsgebiet.
Auf jedes Feld fällt eine Einheit Regen, die flussabwärts weitergegeben
wird. Dank ORDER genügt dafür ein Durchgang."
  (let ((flow (make-array (array-dimensions downstream) :initial-element 1)))
    (dolist (i order flow)
      (let ((target (row-major-aref downstream i)))
        (when target
          (incf (row-major-aref flow target) (row-major-aref flow i)))))))

(defun river-width (amount largest max-width)
  "Breite eines Flusses mit der Wassermenge AMOUNT, 1 bis MAX-WIDTH.
Sie richtet sich nach dem Anteil an der größten Wassermenge der Karte
\(LARGEST). Die festen Untergrenzen verhindern, dass auf kleinen Karten
schon Bäche breit werden."
  (min max-width
       (1+ (floor (* max-width amount) largest))
       (cond ((< amount 120) 1)
             ((< amount 350) 2)
             (t 3))))

(defun widen-rivers (rng height-map water rivers narrow downstream order
                     max-width)
  "Verbreitert wasserreiche Flüsse in RIVERS auf bis zu MAX-WIDTH Felder.
Felder in NARROW (die Arme eines Deltas) bleiben ein Feld breit.
Liefert ein Array mit der Breite an jedem ursprünglichen Flussfeld."
  (let* ((flow (flow-map downstream order))
         (widths (make-array (array-dimensions rivers) :initial-element 0))
         (cells (remove-if-not (lambda (i) (row-major-aref rivers i)) order))
         (largest (loop for i in cells
                        maximize (row-major-aref flow i)))
         ;; Wie ein Pinsel, der den Fluss entlanggezogen wird: für Breite
         ;; 2 ein Quadrat aus 2x2 Feldern, für Breite 3 ein Kreuz. Auf
         ;; welcher Seite das Quadrat liegt, ist zufällig.
         (dx (if (zerop (funcall rng 2)) 1 -1))
         (dy (if (zerop (funcall rng 2)) 1 -1))
         (square (list (list dx 0) (list 0 dy) (list dx dy))))
    ;; Ein neues Feld bekommt die Höhe des niedrigsten Flussfeldes direkt
    ;; neben ihm. Sein Wasser kann also immer dorthin abfließen, und es
    ;; entstehen keine Löcher im Flussbett.
    (dolist (i (reverse cells) widths)
      (let ((width (if (row-major-aref narrow i)
                       1
                       (river-width (row-major-aref flow i)
                                    largest max-width))))
        (setf (row-major-aref widths i) width)
        (dolist (n (case width
                     (1 '())
                     (2 (neighbours rivers i square))
                     (t (neighbours rivers i *4-neighbours*))))
          (when (and (not (row-major-aref rivers n))
                     (not (row-major-aref water n))
                     ;; Das Eckfeld des Quadrats nur, wenn es Anschluss hat.
                     (touches-p rivers n)
                     ;; Delta-Arme sollen getrennt bleiben.
                     (not (touches-p narrow n))
                     ;; Nur an der Mündung bis ans Meer heran.
                     (or (touches-p water i)
                         (not (touches-p water n))))
            (setf (row-major-aref rivers n) t
                  (row-major-aref height-map n)
                  (loop for m in (neighbours rivers n *4-neighbours*)
                        when (row-major-aref rivers m)
                          minimize (row-major-aref height-map m)))))))))


;;;; ------------------------------------------------------------------
;;;; Schritt 4: Feuchtigkeit
;;;; ------------------------------------------------------------------

(defun make-moisture-map (rng water delta feature-size)
  "Feuchtigkeit: Rauschen plus Zuschlag, der mit dem Abstand zum Wasser
exponentiell abnimmt. Rund um die Arme eines Deltas (Felder in DELTA)
ist es besonders feucht, dort entsteht meist Sumpf. Die absoluten Werte sind bedeutungslos, da später
nur ihre Ränge benutzt werden."
  (destructuring-bind (width height) (array-dimensions water)
    (let ((noise (make-fractal-noise rng feature-size 3))
          (distances (distances-to water))
          (delta-distances (distances-to delta))
          (map (make-array (list width height))))
      (dotimes (x width map)
        (dotimes (y height)
          (let ((distance (aref distances x y))
                (delta-distance (aref delta-distances x y)))
            (setf (aref map x y)
                  (+ (funcall noise x y)
                     (if (and delta-distance (<= delta-distance 2))
                         1.5d0
                         0d0)
                     (if distance
                         (* 0.3d0 (exp (- (/ distance 4d0))))
                         0d0)))))))))


;;;; ------------------------------------------------------------------
;;;; Schritt 5: Geländetyp
;;;; ------------------------------------------------------------------

(defun classify (height-rank moisture-rank)
  "Wählt den Geländetyp eines Landfeldes.
Beide Argumente sind Ränge von 0 bis 1 innerhalb der Landfelder.
Hier lässt sich die Zusammensetzung der Landschaft am einfachsten ändern."
  (cond
    ;; In der Höhe entscheidet nur die Höhe: oberste 10 % Gebirge,
    ;; die 17 % darunter Hügel.
    ((>= height-rank 0.90d0) :mountain)
    ((>= height-rank 0.73d0) :hills)
    ;; Sumpf braucht beides: tief gelegen und sehr feucht.
    ((and (< height-rank 0.35d0) (>= moisture-rank 0.80d0)) :swamp)
    ;; Sonst von trocken nach feucht. Weil sich die Feuchtigkeit
    ;; allmählich ändert, grenzt Wüste kaum je direkt an dichten Wald.
    ((< moisture-rank 0.10d0) :desert)
    ((< moisture-rank 0.24d0) :stony-plain)
    ((< moisture-rank 0.55d0) :meadow)
    ((< moisture-rank 0.75d0) :light-wood)
    (t :dense-wood)))

(defun make-kind-map (height-map moisture-map water)
  "Liefert ein Array mit dem Geländetyp jedes Feldes."
  (let* ((land (remove-if (lambda (i) (row-major-aref water i))
                          (all-indices water)))
         (height-ranks (ranks height-map land))
         (moisture-ranks (ranks moisture-map land))
         (kinds (make-array (array-dimensions water)
                            :initial-element :water)))
    (dolist (i land kinds)
      (setf (row-major-aref kinds i)
            (classify (row-major-aref height-ranks i)
                      (row-major-aref moisture-ranks i))))))


;;;; ------------------------------------------------------------------
;;;; Schritt 6: Glätten
;;;; ------------------------------------------------------------------

(defun most-frequent (items)
  "Das häufigste Element der nichtleeren Liste ITEMS."
  (let ((best (first items))
        (best-count 0))
    (dolist (item (remove-duplicates items) best)
      (let ((count (count item items)))
        (when (> count best-count)
          (setf best item
                best-count count))))))

(defun smooth (kinds)
  "Liefert eine Kopie von KINDS ohne einzelne Ausreißerfelder.
Ein Landfeld mit höchstens einem gleichartigen Nachbarn (von acht)
übernimmt den häufigsten Landtyp seiner Umgebung. Wasser bleibt
unangetastet, sonst würden die schmalen Flüsse unterbrochen."
  (let ((result (make-array (array-dimensions kinds))))
    (dotimes (i (array-total-size kinds) result)
      (let* ((kind (row-major-aref kinds i))
             (around (loop for n in (neighbours kinds i *8-neighbours*)
                           collect (row-major-aref kinds n)))
             (land (remove :water around)))
        ;; Gelesen wird aus KINDS, geschrieben nach RESULT. So hängt
        ;; das Ergebnis nicht von der Reihenfolge der Felder ab.
        (setf (row-major-aref result i)
              (if (and land
                       (not (eq kind :water))
                       (<= (count kind around) 1))
                  (most-frequent land)
                  kind))))))


;;;; ------------------------------------------------------------------
;;;; Schritt 7: Siedlungen
;;;; ------------------------------------------------------------------
;;;;
;;;; Jedes Landfeld eines Kontinents wird als Bauplatz bewertet: Nähe zu
;;;; Fluss und Küste, fruchtbares Umland, dazu etwas Zufall. Dann wird
;;;; reihum der jeweils beste Platz besiedelt, der genug Abstand zu den
;;;; vorhandenen Siedlungen hat. Städte wählen zuerst.

(defparameter *fertility*
  '((:meadow . 1d0) (:light-wood . 0.7d0) (:dense-wood . 0.4d0)
    (:hills . 0.4d0) (:stony-plain . 0.2d0))
  "Wert der Geländetypen als Umland einer Siedlung. Nicht genannte: 0.")

(defun fertility (kinds index)
  "Mittlerer Wert der Landfelder im Umkreis von zwei Feldern um INDEX."
  (destructuring-bind (width height) (array-dimensions kinds)
    (destructuring-bind (x y) (cell-position kinds index)
      (let ((total 0d0)
            (count 0))
        (loop for nx from (max 0 (- x 2)) to (min (1- width) (+ x 2))
              do (loop for ny from (max 0 (- y 2)) to (min (1- height) (+ y 2))
                       for kind = (aref kinds nx ny)
                       unless (eq kind :water)
                         do (incf count)
                            (incf total (or (cdr (assoc kind *fertility*))
                                            0d0))))
        (/ total (max 1 count))))))

(defun nearness (distance reach)
  "1 direkt neben dem Ziel, linear fallend auf 0 ab REACH Feldern weiter.
DISTANCE ist NIL, wenn es gar kein Ziel gibt."
  (if distance
      (max 0d0 (- 1d0 (/ (1- distance) reach)))
      0d0))

(defun site-value (type river-distance shore-distance fertility)
  "Bewertet einen Bauplatz für eine Siedlung vom TYPE :CITY oder :VILLAGE.
Liefert NIL, wenn er nicht in Frage kommt. Hier lässt sich am
einfachsten ändern, wo Siedlungen entstehen."
  (let ((river (nearness river-distance 4))
        (shore (nearness shore-distance 4)))
    (ecase type
      ;; Städte liegen immer direkt am Wasser. Am besten ist eine
      ;; Flussmündung, denn dort zählt beides und ein Zuschlag dazu.
      (:city (when (or (= river 1) (= shore 1))
               (+ (* 2 river)
                  (* 1.5d0 shore)
                  (if (and (>= river 0.75d0) (>= shore 0.75d0)) 1.5d0 0d0)
                  (* 1.5d0 fertility))))
      ;; Dörfer leben von ihrem Umland und dürfen auch abseits liegen.
      (:village (+ (* 1.5d0 river)
                   shore
                   (* 2 fertility))))))

(defun choose-sites (map values count spacing taken)
  "Wählt bis zu COUNT Bauplätze mit möglichst hohem Wert.
VALUES ist eine Liste von Paaren (WERT . INDEX), TAKEN die Liste der
schon besiedelten Felder. SPACING ist der gewünschte Mindestabstand. Ist
kein Platz mehr frei, wird er schrittweise verringert, aber nicht unter
2 Felder; Siedlungen liegen also nie direkt nebeneinander."
  (let ((sites '()))
    (loop while (and (< (length sites) count) (>= spacing 2))
          do (let ((best nil))
               (loop for site in values
                     when (and (or (null best) (> (car site) (car best)))
                               (loop for other in taken
                                     always (>= (cell-distance map (cdr site)
                                                               other)
                                                spacing)))
                       do (setf best site))
               (cond (best (push (cdr best) sites)
                           (push (cdr best) taken))
                     (t (setf spacing (* 0.8d0 spacing))))))
    (nreverse sites)))

(defun add-settlements (rng kinds water rivers mainlands cities villages)
  "Trägt je Kontinent bis zu CITIES Städte und VILLAGES Dörfer in KINDS
ein (destruktiv). MAINLANDS ist die Liste der Kontinente, jeder eine
Liste seiner Felder. Liefert je Kontinent eine Property-Liste mit den
Positionen (X Y) unter :CITIES und :VILLAGES."
  (let ((river-distances (distances-to rivers))
        (shore-distances
          ;; Ufer von Meer und Seen, also alles Wasser außer Flüssen.
          (let ((mask (make-array (array-dimensions water))))
            (dotimes (i (array-total-size mask) (distances-to mask))
              (setf (row-major-aref mask i)
                    (and (row-major-aref water i)
                         (not (row-major-aref rivers i)))))))
        (taken '()))
    (loop
      for continent in mainlands
      ;; Im Gebirge und im Sumpf wird nicht gebaut.
      for ground = (loop for i in continent
                         unless (member (row-major-aref kinds i)
                                        '(:water :mountain :swamp))
                           collect (cons i (fertility kinds i)))
      collect
      (flet ((settle (type count luck density)
               ;; LUCK ist der Anteil des Zufalls an der Bewertung. Der
               ;; Abstand ergibt sich aus der Fläche je Siedlung.
               (let* ((values
                        (loop for (i . fertility) in ground
                              for value = (site-value
                                           type
                                           (row-major-aref river-distances i)
                                           (row-major-aref shore-distances i)
                                           fertility)
                              when value
                                collect (cons (+ value
                                                 (* luck
                                                    (/ (funcall rng 1000)
                                                       1000d0)))
                                              i)))
                      (spacing (* density
                                  (sqrt (/ (coerce (length continent)
                                                   'double-float)
                                           (max 1 count)))))
                      (sites (choose-sites kinds values count spacing taken)))
                 (dolist (i sites)
                   (push i taken)
                   (setf (row-major-aref kinds i) type))
                 (loop for i in sites collect (cell-position kinds i)))))
        (let ((city-sites (settle :city cities 1d0 0.8d0)))
          (list :cities city-sites
                :villages (settle :village villages 1.5d0 0.6d0)))))))


;;;; ------------------------------------------------------------------
;;;; Hauptfunktion
;;;; ------------------------------------------------------------------

(defun make-landscape (rng width height sea-fraction feature-size
                       continents islands medium-rivers small-rivers
                       max-width delta-chance)
  "Ein Versuch, Gelände und Gewässer zu erzeugen (Schritte 1 bis 3).
Liefert Höhenkarte, Wasserkarte (einschließlich Flüssen), eine Karte der
Delta-Arme, eine Property-Liste mit Kennzahlen, siehe GENERATE-MAP, eine
Karte nur der Flüsse und die Liste der Kontinente (je eine Feldliste)."
  (let* ((shape-map (add-islands rng
                                 (make-shape-map rng width height feature-size
                                                 sea-fraction continents)
                                 islands))
         (height-map (make-height-map rng shape-map feature-size))
         (land (land-mask shape-map))
         (water (make-array (list width height)))
         (rivers (make-array (list width height) :initial-element nil))
         (delta (make-array (list width height) :initial-element nil))
         (regions (components land))
         ;; Als Kontinent zählt, was mindestens 15 % der Landfläche hat.
         (minimum (* 0.15 (reduce #'+ regions :key #'length)))
         (mainlands (remove-if (lambda (cells) (< (length cells) minimum))
                               regions))
         (main-paths '())               ; ein Hauptstrom je Kontinent
         (delta-arms '())               ; zusätzliche Arme aller Deltas
         (continent-info '())
         (medium '())
         (small '()))
    (dotimes (i (array-total-size water))
      (setf (row-major-aref water i) (not (row-major-aref land i))))
    (when mainlands
      (let (;; Das offene Meer ist das Wassergebiet, das den Kartenrand
            ;; und damit Feld 0 enthält. Alles andere sind Seen.
            (ocean (make-array (list width height) :initial-element nil)))
        (dolist (i (find-if (lambda (cells) (member 0 cells))
                            (components water)))
          (setf (row-major-aref ocean i) t))
        ;; Jeder Kontinent bekommt seinen Hauptstrom.
        (dolist (cells mainlands)
          (let* ((coast (coast-cells cells ocean))
                 (span (diameter height-map coast))
                 (path (main-river rng height-map water cells coast span))
                 (mouths 1))
            (carve-valley height-map water rivers path)
            (dolist (i path)
              (setf (row-major-aref rivers i) t))
            (push path main-paths)
            (when (< (funcall rng 1000) (* 1000 delta-chance))
              (multiple-value-bind (arms main-arm)
                  (add-delta rng height-map water rivers cells coast path span)
                (when arms
                  (incf mouths (length arms))
                  (dolist (arm (cons main-arm arms))
                    (dolist (i arm)
                      (setf (row-major-aref delta i) t)))
                  (setf delta-arms (append arms delta-arms)))))
            (push (list :size (length cells)
                        :span span
                        :main-river (length path)
                        :main-river-span
                        (cell-distance height-map (first path)
                                       (first (last path)))
                        :mouths mouths)
                  continent-info)))
        (multiple-value-bind (downstream order)
            (drainage rng height-map water (append main-paths delta-arms))
          ;; Längen sind relativ zum größten Kontinent, damit sie bei
          ;; jeder Kartengröße passen. Erst die mittleren, dann die
          ;; kleinen, weil längere Flüsse mehr freien Platz brauchen.
          (let* ((span (reduce #'max continent-info
                               :key (lambda (c) (getf c :span))))
                 (shortest (max 3 (round (* 0.06 span))))
                 (middle   (max 5 (round (* 0.18 span))))
                 (longest  (max 8 (round (* 0.50 span)))))
            (setf medium (add-rivers rng height-map water rivers downstream
                                     medium-rivers middle longest)
                  small (add-rivers rng height-map water rivers downstream
                                    small-rivers shortest (1- middle))))
          (level-rivers height-map rivers downstream order)
          (let ((widths (widen-rivers rng height-map water rivers delta
                                      downstream order max-width)))
            ;; Größte Breite jedes Hauptstroms in die Kennzahlen aufnehmen.
            (setf continent-info
                  (loop for path in main-paths
                        for continent in continent-info
                        for widest = (loop for i in path
                                           maximize (row-major-aref widths i))
                        collect (append continent
                                        (list :main-river-width widest))))))
        ;; Ab hier zählen Flüsse als Wasser.
        (dotimes (i (array-total-size water))
          (when (row-major-aref rivers i)
            (setf (row-major-aref water i) t)))))
    (values height-map water delta
            (list :continents (nreverse continent-info) ; größter zuerst
                  :islands (count-if (lambda (cells)
                                       (<= 4 (length cells)))
                                     (set-difference regions mainlands))
                  :medium-rivers medium
                  :small-rivers small)
            rivers
            mainlands)))                ; ebenfalls der größte zuerst

(defun shortcomings (info continents islands medium-rivers small-rivers)
  "Bewertet, wie weit eine Landschaft die Anforderungen verfehlt.
0 heißt: alles erfüllt. Am schwersten wiegen eine falsche Zahl von
Kontinenten und zu kurze Hauptströme. Von Inseln und Nebenflüssen
genügen 3, falls mehr gewünscht waren."
  (flet ((missing (wanted actual)
           (max 0 (- (min 3 wanted) actual))))
    (+ (* 10 (abs (- continents (length (getf info :continents)))))
       (* 10 (count-if (lambda (continent)
                         (< (getf continent :main-river-span)
                            (/ (getf continent :span) 2)))
                       (getf info :continents)))
       (missing islands (getf info :islands))
       (missing medium-rivers (length (getf info :medium-rivers)))
       (missing small-rivers (length (getf info :small-rivers))))))

(defun generate-map (width height
                     &key
                       (seed (random (expt 2 32) (make-random-state t)))
                       (sea-fraction 0.5)
                       (feature-size 40)
                       continents
                       (islands 6)
                       (medium-rivers 5)
                       (small-rivers 8)
                       (river-width 3)
                       (delta-chance 0.6)
                       (cities 3)
                       (villages 10))
  "Erzeugt eine Landschaft als Array der Dimension (WIDTH HEIGHT) aus TILEs:
ein bis drei Kontinente und einige Inseln, ringsum von Meer umgeben. Auf
jedem Kontinent fließt ein Hauptstrom, dessen Quelle und Mündung
mindestens den halben Durchmesser des Kontinents auseinanderliegen.

SEED           Ganze Zahl. Gleicher Seed (bei sonst gleichen Argumenten)
               ergibt dieselbe Karte. Ohne Angabe zufällig.
SEA-FRACTION   Anteil von Meer und Seen, bevor Inseln und Flüsse
               hinzukommen.
FEATURE-SIZE   Ungefähre Größe von Buchten und Bergzügen in Feldern.
CONTINENTS     Anzahl der Kontinente, 1 bis 3. Ohne Angabe ausgelost, siehe
               CHOOSE-CONTINENTS: ab 100x100 meist 2 oder 3, sonst 1.
ISLANDS        Höchstzahl zusätzlich angelegter Inseln.
MEDIUM-RIVERS  Höchstzahl mittlerer Flüsse.
SMALL-RIVERS   Höchstzahl kleiner Flüsse.
RIVER-WIDTH    Größte Breite von Flüssen in Feldern, 1 bis 3. Wie breit ein
               Fluss tatsächlich wird, hängt von seiner Wassermenge ab.
DELTA-CHANCE   Wahrscheinlichkeit (0 bis 1), dass ein Hauptstrom ein Delta
               bekommt. Ohne Platz an der Küste entfällt es.
CITIES         Höchstzahl der Städte je Kontinent. Sie liegen immer direkt
               an Fluss, Meer oder See, bevorzugt an Flussmündungen.
VILLAGES       Höchstzahl der Dörfer je Kontinent. Auch sie bevorzugen
               Wassernähe, daneben aber fruchtbares Umland.

Weitere Rückgabewerte:
  2. der benutzte Seed
  3. Property-Liste mit Kennzahlen:
     :CONTINENTS     je Kontinent eine Property-Liste, der größte zuerst:
                     :SIZE (Felder), :SPAN (Durchmesser), :MAIN-RIVER
                     (Länge), :MAIN-RIVER-SPAN (Luftlinie),
                     :MAIN-RIVER-WIDTH (größte Breite), :MOUTHS
                     (Zahl der Mündungsarme; über 1 = Delta) sowie
                     :CITIES und :VILLAGES (Listen der Positionen (X Y))
     :ISLANDS        Anzahl der Inseln ab 4 Feldern
     :MEDIUM-RIVERS  Liste der Längen
     :SMALL-RIVERS   Liste der Längen

Auf sehr kleinen Karten ist für all das kein Platz. Dann gibt es eine
Warnung und die beste gefundene Karte."
  (check-type width (integer 1))
  (check-type height (integer 1))
  (check-type seed integer)
  (check-type sea-fraction (real 0 1))
  (check-type feature-size (real (0)))
  (check-type continents (or null (integer 1 3)))
  (check-type islands (integer 0))
  (check-type medium-rivers (integer 0))
  (check-type small-rivers (integer 0))
  (check-type river-width (integer 1 3))
  (check-type delta-chance (real 0 1))
  (check-type cities (integer 0))
  (check-type villages (integer 0))
  (let* ((rng (make-rng seed))
         ;; Die Zahl wird nur einmal ausgelost, vor allen Versuchen.
         ;; Sonst setzten sich die leichter erfüllbaren Fälle durch.
         (continents (or continents (choose-continents rng width height)))
         (best nil)
         (best-score nil))
    ;; Passt eine Landschaft nicht, wird mit demselben Zufallsgenerator
    ;; die nächste versucht. Das Ergebnis hängt weiter nur vom Seed ab.
    (loop repeat 20
          until (eql best-score 0)
          do (multiple-value-bind (height-map water delta info rivers mainlands)
                 (make-landscape rng width height sea-fraction feature-size
                                 continents islands
                                 medium-rivers small-rivers
                                 river-width delta-chance)
               (let ((score (shortcomings info continents islands
                                          medium-rivers small-rivers)))
                 (when (or (null best-score) (< score best-score))
                   (setf best (list height-map water delta info rivers mainlands)
                         best-score score)))))
    (when (plusp best-score)
      (warn "Karte ~Dx~D (Seed ~D) erfüllt nicht alle Anforderungen."
            width height seed))
    (destructuring-bind (height-map water delta info rivers mainlands) best
      (let* ((moisture-map (make-moisture-map rng water delta
                                              feature-size))
             (kinds (smooth (make-kind-map height-map moisture-map water)))
             ;; Erst nach dem Glätten, das einzelne Felder entfernt. Und
             ;; als letzter Nutzer von RNG: So ändern CITIES und VILLAGES
             ;; nichts am Gelände.
             (settlements (add-settlements rng kinds water rivers mainlands
                                           cities villages))
             (result (make-array (list width height))))
        (setf (getf info :continents)
              (mapcar #'append (getf info :continents) settlements))
        ;; Zuletzt Höhe und Geländetyp zu TILE-Objekten zusammenführen.
        (dotimes (i (array-total-size result))
          (setf (row-major-aref result i)
                (make-instance 'tile
                               :kind (row-major-aref kinds i)
                               :height (row-major-aref height-map i))))
        (values result seed info)))))


;;;; ------------------------------------------------------------------
;;;; Vorschau
;;;; ------------------------------------------------------------------

(defparameter *kind-characters*
  '((:mountain . #\^) (:hills . #\n) (:dense-wood . #\#)
    (:light-wood . #\+) (:swamp . #\%) (:water . #\~)
    (:desert . #\:) (:stony-plain . #\,) (:meadow . #\.)
    (:city . #\C) (:village . #\v))
  "Zeichen für die ASCII-Darstellung in PRINT-MAP.")

(defun print-map (map &optional (stream *standard-output*))
  "Gibt die MAP als ASCII-Grafik aus, ein Zeichen pro Feld."
  (destructuring-bind (width height) (array-dimensions map)
    (dotimes (y height)
      (dotimes (x width)
        (write-char (cdr (assoc (tile-kind (aref map x y))
                                *kind-characters*))
                    stream))
      (terpri stream))
    (values)))
