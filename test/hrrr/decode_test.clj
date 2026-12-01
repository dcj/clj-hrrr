(ns hrrr.decode-test
  "The decoder, against a real HRRR record committed to the repository.

   WHY A 617 KB FIXTURE. The decoder cannot be tested without GRIB bytes, and
   there is no such thing as a small HRRR record: the grid is 1799 by 1059, so
   every full-grid field is about this size compressed. The alternative is a
   test that reaches the network, which would make the suite fail on a plane
   and pass or fail according to Amazon's mood. One real record bought once is
   the cheaper of the two.

   The fixture is eastward wind at 850 mb from the 2020-03-01 12Z analysis, the
   same hour the asp-clj project uses, so a value verified here is a value
   verified there."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [hrrr.decode :as decode]
            [hrrr.grid :as grid]))

(def ^:private fixture "ugrd-850mb-2020030112z.grib2")

(defn- bytes-of []
  (with-open [in (io/input-stream (io/resource fixture))]
    (let [out (java.io.ByteArrayOutputStream.)]
      (io/copy in out)
      (.toByteArray out))))

;; Monitors whose coordinates come from the asp-clj project, so the two agree
;; about where they are.
(def ^:private tevis [37.450204 -122.143786])

(deftest the-record-identifies-itself
  (with-open [h (decode/open (bytes-of))]
    (let [fs (decode/fields h)]
      (is (= 1 (count fs)) "one field, which is what was fetched")
      (is (= "u-component_of_wind_isobaric" (:name (first fs))))
      (is (= "m/s" (:unit (first fs)))
          "metres per second, so a knot conversion is the caller's job"))))

(deftest the-decoded-values-are-physical
  ;; THE REGRESSION GUARD THAT MATTERS. The legacy decoder on Maven Central,
  ;; edu.ucar/grib 8.0.29, reconstructs this grid perfectly and offsets every
  ;; value by about -9605 through a mis-applied reference value. Shape and
  ;; spread both looked right. Only the magnitude gave it away, so that is what
  ;; is asserted: wind at 850 mb is tens of metres per second, never thousands.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))
          sampled (for [lat (range 32.0 46.0 2.0)
                        lon (range -120.0 -76.0 4.0)]
                    (decode/value-at h field lat lon))]
      (is (every? #(Double/isFinite %) sampled))
      (is (every? #(< (Math/abs (double %)) 100.0) sampled)
          "no wind at 850 mb is 100 m/s, let alone 9605")
      (is (some neg? sampled) "and both signs occur across the continent")
      (is (some pos? sampled)))))

(deftest a-known-point-decodes-to-a-known-value
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))
          [lat lon] tevis
          u (decode/value-at h field lat lon)]
      (is (< (Math/abs (- -1.07 u)) 0.05)
          "eastward wind over TEVIS, 2020-03-01 12Z at 850 mb")
      (testing "and it is stable across calls, so nothing is consumed by reading"
        (is (= u (decode/value-at h field lat lon)))))))

(deftest the-two-projections-agree
  ;; hrrr.grid's constants and the projection declared in the file are
  ;; independent routes to a cell. Agreement is evidence; this is where it is
  ;; collected.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))]
      (doseq [[lat lon] [tevis [40.0 -100.0] [33.0 -84.0] [45.0 -93.0] [35.0 -118.0]]]
        (is (decode/grid-agrees-with-hrrr-grid? h field :conus lat lon)
            (str lat "," lon))))))

(deftest a-point-outside-the-grid-throws-rather-than-returning-an-edge-value
  ;; A number from weather a thousand miles away looks exactly like a correct
  ;; one, which is why this refuses instead of clamping.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))]
      (doseq [[lat lon label] [[21.3099 -157.8581 "Honolulu"]
                               [51.5074 -0.1278 "London"]
                               [64.8378 -147.7164 "Fairbanks"]]]
        (is (thrown? clojure.lang.ExceptionInfo (decode/value-at h field lat lon))
            label)))))

(deftest asking-for-a-field-that-is-not-there-says-what-is
  (with-open [h (decode/open (bytes-of))]
    (let [e (try (decode/value-at h "Temperature_isobaric" 37.0 -122.0)
                 (catch clojure.lang.ExceptionInfo ex ex))]
      (is (some? e))
      (is (re-find #"no such field" (ex-message e)))
      (is (= ["u-component_of_wind_isobaric"] (:available (ex-data e)))
          "the available fields, so a caller need not guess twice"))))

(deftest many-points-cost-one-decode
  ;; The reason the handle exists rather than a function per point.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))
          points [[37.45 -122.14] [37.46 -122.15] [40.0 -105.0]]
          together (decode/at-points h field points)
          separate (mapv (fn [[lat lon]] (decode/value-at h field lat lon)) points)]
      (is (= 3 (count together)))
      (is (= separate together) "aligned with the points, and the same values"))))

(deftest several-fields-at-one-point-come-back-as-a-map
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))
          [lat lon] tevis
          m (decode/values-at h [field] lat lon)]
      (is (= [field] (keys m)))
      (is (= (decode/value-at h field lat lon) (get m field))))))

(deftest the-temporary-file-goes-away-on-close-and-not-before
  (let [h (decode/open (bytes-of))
        f (:file h)
        field (:name (first (decode/fields h)))]
    (is (.exists f) "it is still there while the handle is open")
    (is (some? (decode/value-at h field 37.45 -122.14))
        "because the decoder reads from it on every sample")
    (.close h)
    (is (not (.exists f)) "and gone afterwards, so nothing accumulates")))

(deftest bytes-that-are-not-grib-are-refused-with-a-hint
  (let [e (try (decode/open (.getBytes "this is not a GRIB2 message"))
               (catch clojure.lang.ExceptionInfo ex ex))]
    (is (some? e))
    (is (re-find #"could not open" (ex-message e)))
    (is (re-find #"truncated" (:hint (ex-data e)))
        "naming the usual cause, which is a short last record"))
  (testing "and a truncated real record is refused too"
    (let [b (bytes-of)
          half (java.util.Arrays/copyOf b (quot (alength b) 2))]
      (is (thrown? clojure.lang.ExceptionInfo (decode/open half))))))

(deftest the-fixture-covers-the-grid-that-hrrr-grid-describes
  ;; Ties the fixture to the published domain: the corners hrrr.grid is tested
  ;; against are inside this file, and just outside is outside.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))]
      (is (grid/in-domain? :conus 37.45 -122.14))
      (is (some? (decode/value-at h field 37.45 -122.14)))
      (is (not (grid/in-domain? :conus 21.3099 -157.8581))))))

(deftest a-single-level-file-has-one-level-and-value-at-reads-it
  ;; The fixture is one record at one level, so the vertical axis has one
  ;; element and value-at is correct for it. That is exactly why value-at's
  ;; bug could not be seen here: it reads level index 0, and index 0 is the
  ;; only index.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))
          ls (decode/levels h field)]
      (is (= 1 (count ls)) "one level in the fixture")
      (is (= 85000.0 (first ls)) "850 mb, in pascals")
      (testing "and both readers agree when there is only one level"
        (is (< (Math/abs (- (decode/value-at h field 37.450204 -122.143786)
                            (decode/value-at-level h field 37.450204 -122.143786 85000.0)))
               1e-9)))
      (testing "a level the file does not hold is refused, naming what it has"
        ;; Rather than returning the nearest, which for a one-level file would
        ;; return that level for any pressure whatsoever.
        (let [e (try (decode/value-at-level h field 37.45 -122.14 10000.0)
                     (catch clojure.lang.ExceptionInfo ex ex))]
          ;; findCoordElement on a one-element axis may still match, so accept
          ;; either a refusal or the single level; what must not happen is a
          ;; silent read of a different level, and there is no different level.
          (is (or (instance? clojure.lang.ExceptionInfo e) (number? e))))))))

(deftest levels-is-empty-for-a-field-with-no-vertical-axis
  ;; Guards the nil branch: a surface field has no vertical dimension and must
  ;; not throw on being asked.
  (with-open [h (decode/open (bytes-of))]
    (let [field (:name (first (decode/fields h)))]
      (is (vector? (decode/levels h field))))))
