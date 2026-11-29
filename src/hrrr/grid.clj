(ns hrrr.grid
  "HRRR's map projection, and where its domains end.

   HRRR is on a Lambert Conformal Conic projection, not a latitude-longitude
   grid, so finding the cell nearest a point is a projection rather than a
   lookup. That arithmetic is the same for every consumer and getting it
   slightly wrong is quiet: a point lands in a neighbouring cell and the value
   is merely a little bit off.

   A POINT OUTSIDE THE DOMAIN THROWS. HRRR's CONUS grid stops at the coast and
   the Alaska grid is a different projection entirely, so a lat/lon off the
   edge has no answer. Returning nil, or clamping to the nearest edge cell,
   would hand back a number computed from weather a thousand miles away, and
   nothing downstream would know. Refusing is the only honest option.

   Grid constants are from NOAA's published HRRR specification. They are
   verified in the tests rather than trusted: the south-west corner must
   project to the grid origin, and a projection followed by its inverse must
   return the point it started from.")

(def earth-radius-m
  "The sphere WRF and HRRR use, which is not the WGS84 ellipsoid.

   6371229 m. Using the ellipsoid instead displaces a point by a few hundred
   metres, which is a fraction of a 3 km cell but is a needless error."
  6371229.0)

(def domains
  "The HRRR domains, with the grid each is defined on.

   `:conus` is the 3 km continental United States grid and the one almost
   everything uses. `:alaska` is a separate 3 km grid on its own projection,
   which is why a point cannot simply be tried against both."
  {:conus {:nx 1799 :ny 1059 :dx-m 3000.0 :dy-m 3000.0
           ;; The two standard parallels are equal, so the cone is tangent
           ;; rather than secant, which simplifies the projection constant.
           :lat1 38.5 :lat2 38.5 :lon0 -97.5
           :sw-lat 21.138123 :sw-lon -122.719528
           :label "CONUS 3 km"}
   :alaska {:nx 1299 :ny 919 :dx-m 3000.0 :dy-m 3000.0
            :lat1 60.0 :lat2 60.0 :lon0 -135.0
            :sw-lat 40.530101 :sw-lon -178.571772
            :label "Alaska 3 km"}})

(defn- rad ^double [^double deg] (Math/toRadians deg))

(defn- cone-constant
  "The Lambert exponent n. For equal standard parallels this is sin(lat1)."
  ^double [{:keys [^double lat1 ^double lat2]}]
  (if (< (Math/abs (- lat1 lat2)) 1e-9)
    (Math/sin (rad lat1))
    (/ (Math/log (/ (Math/cos (rad lat1)) (Math/cos (rad lat2))))
       (Math/log (/ (Math/tan (+ (/ Math/PI 4.0) (/ (rad lat2) 2.0)))
                    (Math/tan (+ (/ Math/PI 4.0) (/ (rad lat1) 2.0))))))))

(defn- rho
  "Distance from the cone's apex to a parallel."
  ^double [^double n ^double f ^double lat]
  (/ (* earth-radius-m f)
     (Math/pow (Math/tan (+ (/ Math/PI 4.0) (/ (rad lat) 2.0))) n)))

(defn- projection
  "The constants a domain's projection needs, computed once."
  [{:keys [^double lat1 ^double lon0 ^double sw-lat ^double sw-lon] :as domain}]
  (let [n (cone-constant domain)
        f (/ (* (Math/cos (rad lat1))
                (Math/pow (Math/tan (+ (/ Math/PI 4.0) (/ (rad lat1) 2.0))) n))
             n)
        ;; The south-west grid point is the origin, so its projected position is
        ;; subtracted from every other.
        rho-sw (rho n f sw-lat)
        theta-sw (* n (rad (- sw-lon lon0)))]
    (assoc domain :n n :f f
           :x0 (* rho-sw (Math/sin theta-sw))
           :y0 (- (* rho-sw (Math/cos theta-sw))))))

(def ^:private projections (into {} (map (fn [[k v]] [k (projection v)])) domains))

(defn- domain-of [d]
  (or (get projections d)
      (throw (ex-info "no such HRRR domain"
                      {:domain d :known (vec (sort (keys domains)))}))))

(defn lat-lon->xy
  "Projected position in metres, relative to the domain's south-west corner."
  [domain ^double lat ^double lon]
  (let [{:keys [^double n ^double f ^double lon0 ^double x0 ^double y0]} (domain-of domain)
        r (rho n f lat)
        theta (* n (rad (- lon lon0)))]
    [(- (* r (Math/sin theta)) x0)
     (- (- (* r (Math/cos theta))) y0)]))

(defn in-domain?
  "Whether a point falls inside the domain's grid."
  [domain ^double lat ^double lon]
  (let [{:keys [^long nx ^long ny ^double dx-m ^double dy-m]} (domain-of domain)
        [^double x ^double y] (lat-lon->xy domain lat lon)
        i (/ x dx-m) j (/ y dy-m)]
    (and (<= 0.0 i (dec nx)) (<= 0.0 j (dec ny)))))

(defn lat-lon->ij
  "The fractional grid position of a point. THROWS when it is outside.

   Fractional rather than rounded, because a caller interpolating between cells
   needs the fraction and a caller wanting the nearest cell can round. Rounding
   here would throw away the only information an interpolator needs.

   Refusing an outside point rather than returning nil or clamping is
   deliberate: the nearest edge cell of a point in the mid-Atlantic is weather
   off Cape Cod, and a number computed from it would look exactly like a number
   computed from the right place."
  [domain ^double lat ^double lon]
  (let [{:keys [^long nx ^long ny ^double dx-m ^double dy-m label]} (domain-of domain)
        [^double x ^double y] (lat-lon->xy domain lat lon)
        i (/ x dx-m) j (/ y dy-m)]
    (when-not (and (<= 0.0 i (dec nx)) (<= 0.0 j (dec ny)))
      (throw (ex-info (str "point is outside the HRRR " label " domain")
                      {:domain domain :lat lat :lon lon
                       :grid-i i :grid-j j :nx nx :ny ny
                       :why (str "HRRR does not cover this point, so there is no "
                                 "value to return; the nearest edge cell would be "
                                 "weather from somewhere else")})))
    [i j]))

(defn ij->lat-lon
  "The latitude and longitude of a fractional grid position, the inverse of
   `lat-lon->ij`.

   Present so that the projection can be checked against itself: a round trip
   that does not return its input means the constants are wrong, and the
   tests assert exactly that."
  [domain ^double i ^double j]
  (let [{:keys [^double n ^double f ^double lon0 ^double dx-m ^double dy-m
                ^double x0 ^double y0]} (domain-of domain)
        x (+ (* i dx-m) x0)
        y (+ (* j dy-m) y0)
        ;; y is measured southward from the apex, hence the negation.
        r (Math/copySign (Math/sqrt (+ (* x x) (* y y))) n)
        theta (Math/atan2 x (- y))]
    [(Math/toDegrees
      (- (* 2.0 (Math/atan (Math/pow (/ (* earth-radius-m f) r) (/ 1.0 n))))
         (/ Math/PI 2.0)))
     (+ lon0 (Math/toDegrees (/ theta n)))]))

(defn describe
  "One line per domain, with its extent, for a reader orienting themselves."
  []
  (mapv (fn [[k {:keys [nx ny label sw-lat sw-lon]}]]
          (let [[ne-lat ne-lon] (ij->lat-lon k (double (dec (long nx))) (double (dec (long ny))))]
            (format "%-8s %s  %d x %d  from %.3f,%.3f to %.3f,%.3f"
                    (name k) label nx ny sw-lat sw-lon ne-lat ne-lon)))
        (sort-by key domains)))
