(ns hrrr.decode
  "GRIB2 bytes to numbers, as a handle you open, sample, and close.

   BEHIND THE `:grib` ALIAS, because this is the only namespace needing a GRIB
   decoder and a consumer that wants bytes should not pay for one. It also
   needs a repository Maven Central is not:

     :mvn/repos {\"unidata-all\" {:url \"https://artifacts.unidata.ucar.edu/repository/unidata-all/\"}}
     :aliases {:grib {:extra-deps {edu.ucar/grib      {:mvn/version \"5.5.3\"}
                                   edu.ucar/cdm-core  {:mvn/version \"5.5.3\"}}}}

   Central carries only the abandoned 4.x line and a legacy standalone decoder,
   `edu.ucar/grib 8.0.29`. That one is tempting, being a megabyte against
   twenty, and it is wrong: it reconstructs the grid correctly, 1799 by 1059
   with a plausible 41 m/s spread across CONUS, while mis-applying the data
   section's reference value so that every value carries a constant offset of
   about -9605. Correct shape and correct spread with a constant offset is the
   most dangerous kind of wrong, so the maintained library is worth its size.

   A HANDLE RATHER THAN A FUNCTION, because the decoder reads lazily from the
   file and a realistic job samples many points from one hour: a series of
   monitors over a time interval wants to decode once and ask repeatedly. So
   the temporary file lives as long as the handle does, and `close` removes it.
   `open` returns something `with-open` accepts.

   The projection is NetCDF-Java's own here, taken from the file's grid
   definition rather than from `hrrr.grid`'s constants. Two independent routes
   to the same cell is a feature: `hrrr.grid` works without this dependency and
   its tests check it against the published corners, while this checks it
   against what the file itself declares."
  (:require [hrrr.grid :as grid])
  (:import (java.io Closeable File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (ucar.nc2.dt.grid GridDataset)))

(defrecord Decoded [^GridDataset dataset ^File file]
  Closeable
  (close [_]
    (try (.close dataset) (finally (.delete file)))))

(defn open
  "Write `grib` to a temporary file, open it, and return a handle.

   Closeable, so `with-open` works. The file is deleted on close, which is the
   only thing that removes it: nothing here deletes it early, because the
   decoder reads from it on every sample and a caller walking a list of
   monitors is still sampling long after `open` returned."
  ^Closeable [^bytes grib]
  (let [f (.toFile (Files/createTempFile "hrrr" ".grib2" (make-array FileAttribute 0)))]
    (Files/write (.toPath f) grib (make-array java.nio.file.OpenOption 0))
    (try
      (->Decoded (GridDataset/open (.getAbsolutePath f)) f)
      (catch Throwable t
        (.delete f)
        (throw (ex-info "could not open GRIB2 data"
                        {:bytes (alength grib)
                         :hint (str "a truncated subset is the usual cause: a "
                                    "record's length is the distance to the next "
                                    "offset, and the last record runs to the end "
                                    "of the file")}
                        t))))))

(defn fields
  "The fields the handle holds, as `{:name :description :unit}`.

   Named by GRIB convention, so eastward wind is `u-component_of_wind` and the
   level is part of the name when a file carries several."
  [^Decoded h]
  (mapv (fn [g] {:name (.getFullName g)
                 :description (.getDescription g)
                 :unit (.getUnitsString g)})
        (.getGrids ^GridDataset (:dataset h))))

(defn- grid-named [^Decoded h ^String field]
  (or (.findGridDatatype ^GridDataset (:dataset h) field)
      (throw (ex-info "no such field in this GRIB2 data"
                      {:field field :available (mapv :name (fields h))}))))

(defn value-at
  "One field's value at a latitude and longitude.

   Nearest cell, using the file's own projection. A point outside the grid
   throws rather than returning a value from the edge, for the reason
   `hrrr.grid` gives: a number from weather a thousand miles away looks exactly
   like a correct one."
  ^double [^Decoded h ^String field ^double lat ^double lon]
  (let [g (grid-named h field)
        cs (.getCoordinateSystem g)
        ij (.findXYindexFromLatLon cs (double lat) (double lon) nil)
        [i j] [(aget ^ints ij 0) (aget ^ints ij 1)]]
    (when (or (neg? (int i)) (neg? (int j)))
      (throw (ex-info "point is outside this GRIB2 grid"
                      {:lat lat :lon lon :field field
                       :why (str "the file's own projection places it off the "
                                 "grid; there is no value to return")})))
    (let [arr (.readDataSlice g 0 0 (int j) (int i))]
      (double (.getFloat (.reduce arr) 0)))))

(defn values-at
  "Several fields at one point, as a map of field name to value.

   The shape a caller wants when it needs a wind vector: eastward and northward
   components come from one sample of one handle rather than two traversals."
  [^Decoded h fields lat lon]
  (into {} (map (fn [f] [f (value-at h f (double lat) (double lon))])) fields))

(defn at-points
  "One field at many points, as a vector aligned with `points`.

   The reason the handle exists. A job populating wind for a series of monitors
   over a time interval opens once and calls this, where a function that
   decoded per point would re-read the file for every monitor."
  [^Decoded h ^String field points]
  (mapv (fn [[lat lon]] (value-at h field (double lat) (double lon))) points))

(defn grid-agrees-with-hrrr-grid?
  "Whether the file's own projection and `hrrr.grid`'s constants place a point
   in the same cell, within one cell.

   A check worth having rather than a guarantee worth assuming: the two are
   independent, so agreement is evidence and disagreement means one of them is
   wrong about this file."
  ;; No primitive hints on lat/lon: Clojure allows at most four primitive args.
  [^Decoded h ^String field domain lat lon]
  (let [cs (.getCoordinateSystem (grid-named h field))
        ij (.findXYindexFromLatLon cs (double lat) (double lon) nil)
        [i2 j2] (grid/lat-lon->ij domain (double lat) (double lon))]
    (and (<= (Math/abs (- (double (aget ^ints ij 0)) (double i2))) 1.0)
         (<= (Math/abs (- (double (aget ^ints ij 1)) (double j2))) 1.0))))

(defn levels
  "The vertical coordinate values of one field, in the file's own units.

   For an isobaric field that is pressure in PASCALS, so 85000.0 is 850 mb.
   Empty when the field has no vertical axis.

   WHY THIS EXISTS: a GRIB2 file holding one field at several levels does not
   present several fields. NetCDF-Java gives ONE variable with a vertical
   dimension, so `fields` shows `u-component_of_wind_isobaric` once however many
   levels the file carries, and picking a level is an index into that dimension
   rather than a choice of field. A caller that fetched six levels in one
   request and then read by field name would silently read the first level six
   times."
  [^Decoded h ^String field]
  (let [cs (.getCoordinateSystem (grid-named h field))
        ax (.getVerticalAxis cs)]
    (if ax (vec (.getCoordValues ax)) [])))

(defn value-at-level
  "One field's value at a latitude, longitude and vertical level.

   `level` is in the field's own units, which for an isobaric field is PASCALS:
   pass 85000.0 for 850 mb. The NEAREST level is used, and `levels` tells you
   what was available, so a caller can see how far it had to go.

   Nearest rather than interpolated between levels because HRRR's isobaric
   levels are 25 mb apart, about 700 feet near the surface, and wind shear over
   700 feet is small beside the error already in a one-hour-old analysis.

   `value-at` reads level index 0, which is correct for a single-level file and
   silently wrong for a multi-level one. This is the function to use whenever
   the file might hold more than one level."
  ;; No primitive hints: Clojure allows at most four primitive args and this
  ;; takes five.
  [^Decoded h ^String field lat lon level]
  (let [g (grid-named h field)
        cs (.getCoordinateSystem g)
        ij (.findXYindexFromLatLon cs (double lat) (double lon) nil)
        [i j] [(aget ^ints ij 0) (aget ^ints ij 1)]]
    (when (or (neg? (int i)) (neg? (int j)))
      (throw (ex-info "point is outside this GRIB2 grid"
                      {:lat lat :lon lon :field field :level level})))
    (let [ax (.getVerticalAxis cs)
          k (if ax (.findCoordElement ax (double level)) 0)]
      (when (neg? (int k))
        (throw (ex-info "no such level in this GRIB2 data"
                        {:level level :field field
                         :available (levels h field)
                         :why "findCoordElement returned no index for that value"})))
      (let [arr (.readDataSlice g 0 (int k) (int j) (int i))]
        (double (.getFloat (.reduce arr) 0))))))
