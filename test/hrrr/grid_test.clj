(ns hrrr.grid-test
  "The projection is checked against itself and against published corners,
   because a slightly wrong constant is silent: a point lands in a neighbouring
   cell and the value is merely a little bit off."
  (:require [clojure.test :refer [deftest is testing]]
            [hrrr.grid :as grid]))

(deftest the-south-west-corner-is-the-origin
  (testing "every domain's first grid point projects to exactly (0, 0)"
    ;; The sharpest available check on the projection constants: a wrong cone
    ;; constant or reference longitude would not land on the origin.
    (doseq [[d {:keys [sw-lat sw-lon]}] grid/domains]
      (let [[i j] (grid/lat-lon->ij d sw-lat sw-lon)]
        (is (< (Math/abs (double i)) 1e-6) (str (name d) " i"))
        (is (< (Math/abs (double j)) 1e-6) (str (name d) " j"))))))

(deftest the-projection-inverts
  (testing "a round trip returns the point it started from"
    (doseq [[lat lon] [[37.450204 -122.143786]
                       [37.6188 -122.3750]
                       [40.6398 -73.7789]
                       [25.7932 -80.2906]
                       [47.4502 -122.3088]]]
      (let [[i j] (grid/lat-lon->ij :conus lat lon)
            [lat' lon'] (grid/ij->lat-lon :conus i j)]
        (is (< (Math/abs (- (double lat') lat)) 1e-6) (str lat " lat"))
        (is (< (Math/abs (- (double lon') lon)) 1e-6) (str lon " lon"))))))

(deftest a-point-outside-the-domain-throws
  ;; THE BEHAVIOUR THAT MATTERS MOST. Returning nil would be survivable;
  ;; clamping to the nearest edge cell would not, because a number computed
  ;; from weather a thousand miles away looks exactly like a correct one.
  (testing "well outside CONUS"
    (doseq [[lat lon place] [[51.4700 -0.4543 "London"]
                             [35.5494 139.7798 "Tokyo"]
                             [-33.9461 151.1772 "Sydney"]
                             [64.8378 -147.7164 "Fairbanks, which needs the Alaska domain"]
                             [19.7217 -155.0848 "Hawaii, which HRRR does not cover"]]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"outside the HRRR"
                            (grid/lat-lon->ij :conus lat lon))
          place)))
  (testing "the refusal says where the point fell and why there is no answer"
    (try (grid/lat-lon->ij :conus 51.47 -0.4543)
         (is false "should have thrown")
         (catch clojure.lang.ExceptionInfo e
           (let [d (ex-data e)]
             (is (= :conus (:domain d)))
             (is (number? (:grid-i d)))
             (is (re-find #"somewhere else" (:why d)))))))
  (testing "and in-domain? answers the same question without throwing"
    (is (grid/in-domain? :conus 37.450204 -122.143786))
    (is (not (grid/in-domain? :conus 51.47 -0.4543)))))

(deftest an-unknown-domain-throws-rather-than-defaulting
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no such HRRR domain"
                        (grid/lat-lon->ij :europe 50.0 10.0))))

(deftest the-grid-position-is-fractional
  (testing "so an interpolating caller keeps what it needs"
    (let [[i j] (grid/lat-lon->ij :conus 37.450204 -122.143786)]
      (is (not= (double (long i)) (double i)))
      (is (not= (double (long j)) (double j))))))

(deftest conus-reaches-the-published-corners
  (testing "the north-east corner matches NOAA's specification"
    (let [[lat lon] (grid/ij->lat-lon :conus 1798.0 1058.0)]
      (is (< (Math/abs (- (double lat) 47.84)) 0.05))
      (is (< (Math/abs (- (double lon) -60.92)) 0.05)))))
