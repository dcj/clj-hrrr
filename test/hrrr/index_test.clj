(ns hrrr.index-test
  (:require [clojure.test :refer [deftest is testing]]
            [hrrr.index :as index]
            [hrrr.s3 :as s3]))

(def ^:private sample
  (str "1:0:d=2020030112:REFC:entire atmosphere:anl:\n"
       "2:741175:d=2020030112:TMP:50 mb:anl:\n"
       "7:2736603:d=2020030112:UGRD:50 mb:anl:\n"
       "8:3325167:d=2020030112:VGRD:50 mb:anl:\n"
       "21:7465919:d=2020030112:UGRD:75 mb:anl:\n"))

(deftest a-records-length-is-the-distance-to-the-next
  ;; The index gives offsets and not lengths, so this is derived, and getting
  ;; it wrong truncates a record with no error.
  (let [r (index/parse sample)]
    (is (= 5 (count r)))
    (is (= 741175 (:length (first r))))
    (is (= 588564 (:length (nth r 2))) "the UGRD record at 50 mb")
    (testing "and the final record has no length, because the index cannot say"
      (is (nil? (:length (last r))))
      (is (nil? (:end (last r)))))))

(deftest a-byte-range-is-open-ended-for-the-final-record
  (let [r (index/parse sample)]
    (is (= "2736603-3325166" (index/byte-range (nth r 2))))
    (is (= "7465919-" (index/byte-range (last r))))))

(deftest selection-ands-its-criteria
  (let [r (index/parse sample)]
    (testing "a string, a set, or a predicate"
      (is (= 2 (count (index/select r {:parameter "UGRD"}))))
      (is (= 3 (count (index/select r {:parameter #{"UGRD" "VGRD"}}))))
      (is (= 2 (count (index/select r {:level #(= "50 mb" %)
                                       :parameter #{"UGRD" "VGRD"}})))))
    (testing "an unmatched criterion yields nothing, not everything"
      (is (empty? (index/select r {:parameter "UGRDD"}))))))

(deftest the-levels-present-are-read-from-the-file
  (is (= [50 75] (index/pressure-levels (index/parse sample)))))

(deftest total-bytes-is-nil-when-the-last-record-is-included
  (let [r (index/parse sample)]
    (is (number? (index/total-bytes (butlast r))))
    (is (nil? (index/total-bytes r)))))

(deftest keys-name-the-file-the-bucket-actually-holds
  (testing "verified against the live bucket"
    (is (= "hrrr.20200301/conus/hrrr.t12z.wrfprsf00.grib2"
           (s3/key-for {:date "2020-03-01" :cycle-hour 12})))
    (is (= "hrrr.20200301/conus/hrrr.t00z.wrfprsf06.grib2"
           (s3/key-for {:date "20200301" :cycle-hour 0 :forecast-hour 6})))
    (is (= "hrrr.20200301/alaska/hrrr.t12z.wrfsfcf00.grib2"
           (s3/key-for {:date "2020-03-01" :cycle-hour 12
                        :domain :alaska :product :wrfsfc}))))
  (testing "a malformed date or unknown product throws rather than guessing"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"date must be"
                          (s3/key-for {:date "March 2020" :cycle-hour 0})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no such HRRR product"
                          (s3/key-for {:date "2020-03-01" :cycle-hour 0 :product :wrfxyz})))))
