(ns hrrr.cache-test
  "The record cache, against the committed fixture and a stub fetcher.

   NO NETWORK. The cache's job is to return exactly what the fetcher would and
   to call it only for what is missing, and both are testable by substituting
   the fetcher and counting its calls. A test that reached NOAA would measure
   NOAA."
  (:require [clojure.test :refer [deftest is testing]]
            [hrrr.cache :as cache]
            [hrrr.fetch :as fetch]))

(defn- tmp-root []
  (str (System/getProperty "java.io.tmpdir") "/hrrr-cache-test-"
       (Long/toString (System/nanoTime) 36)))

(def ^:private sel
  [{:parameter "UGRD" :level "850 mb" :forecast "anl" :offset 0 :length 10}
   {:parameter "VGRD" :level "850 mb" :forecast "anl" :offset 10 :length 10}
   {:parameter "UGRD" :level "925 mb" :forecast "anl" :offset 20 :length 10}])

(def ^:private url "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.20210701/conus/hrrr.t11z.wrfprsf00.grib2")

(defn- stub
  "A fetcher that records what it was asked for and returns recognisable bytes."
  [calls]
  (fn [_ selected _]
    (swap! calls conj (mapv (juxt :parameter :level) selected))
    (mapv (fn [r] (assoc r :bytes (.getBytes (str (:parameter r) "/" (:level r)))))
          selected)))

(deftest the-cache-path-is-readable-and-identifies-the-field
  ;; A cache of tens of gigabytes is something a person eventually prunes by
  ;; hand, so the path says which file and which field rather than hashing.
  (let [f (cache/record-file "/r" url (first sel))]
    (is (re-find #"hrrr.20210701" (str f)))
    (is (re-find #"hrrr.t11z.wrfprsf00.grib2" (str f)))
    (is (re-find #"UGRD_850-mb_anl.grib2$" (str f)))))

(deftest the-key-is-the-field-not-the-byte-offset
  ;; Offsets shift when NOAA regenerates a file. A cache keyed on them would
  ;; miss rather than be wrong, which is the better failure and a wasteful one.
  (let [a (cache/record-file "/r" url (first sel))
        b (cache/record-file "/r" url (assoc (first sel) :offset 99999 :length 1))]
    (is (= (str a) (str b)))))

(deftest a-cold-cache-fetches-everything-and-a-warm-one-fetches-nothing
  (let [root (tmp-root) calls (atom [])]
    (with-redefs [fetch/records (stub calls)]
      (let [cold (cache/records url sel {:root root})]
        (is (= 3 (count cold)))
        (is (every? (complement :cached?) cold) "all missed")
        (is (= 1 (count @calls)) "one batched call, not one per record")
        (is (= [["UGRD" "850 mb"] ["VGRD" "850 mb"] ["UGRD" "925 mb"]] (first @calls))))
      (let [warm (cache/records url sel {:root root})]
        (is (every? :cached? warm) "all hit")
        (is (= 1 (count @calls)) "the fetcher was not called again")
        (testing "and the bytes are what the fetcher gave"
          (is (= "UGRD/850 mb" (String. ^bytes (:bytes (first warm))))))))))

(deftest only-the-misses-are-fetched
  ;; The reason to cache per RECORD: two consumers of one hour rarely want the
  ;; same set of levels, because the levels depend on what flew, but they do
  ;; want the same individual records.
  (let [root (tmp-root) calls (atom [])]
    (with-redefs [fetch/records (stub calls)]
      (cache/records url (subvec sel 0 1) {:root root})
      (reset! calls [])
      (let [mixed (cache/records url sel {:root root})]
        (is (= [true false false] (mapv :cached? mixed))
            "the first was cached, the other two were not")
        (is (= [["VGRD" "850 mb"] ["UGRD" "925 mb"]] (first @calls))
            "and only those two were asked for")))))

(deftest the-order-given-is-the-order-returned
  ;; What pairs the results with the request. An earlier version keyed the
  ;; fetched records by a path it had just stripped off, so every key was nil
  ;; and every byte array came back empty.
  (let [root (tmp-root) calls (atom [])]
    (with-redefs [fetch/records (stub calls)]
      (cache/records url (subvec sel 1 2) {:root root})
      (let [out (cache/records url sel {:root root})]
        (is (= [["UGRD" "850 mb"] ["VGRD" "850 mb"] ["UGRD" "925 mb"]]
               (mapv (juxt :parameter :level) out)))
        (is (every? #(pos? (alength ^bytes (:bytes %))) out) "no empty arrays")))))

(deftest no-cache-bypasses-it-entirely
  ;; How a caller verifies the cache returns what the network would.
  (let [root (tmp-root) calls (atom [])]
    (with-redefs [fetch/records (stub calls)]
      (cache/records url sel {:root root})
      (reset! calls [])
      (let [out (cache/records url sel {:root root :no-cache? true})]
        (is (every? (complement :cached?) out))
        (is (= 1 (count @calls)) "fetched despite being cached")))))

(deftest concatenated-reports-its-hit-rate
  ;; A caller that cannot see its hit rate cannot tell a working cache from a
  ;; missing one.
  (let [root (tmp-root) calls (atom [])]
    (with-redefs [fetch/records (stub calls)]
      (let [cold (cache/concatenated url sel {:root root})
            warm (cache/concatenated url sel {:root root})]
        (is (= {:cached 0 :fetched 3} (select-keys cold [:cached :fetched])))
        (is (= {:cached 3 :fetched 0} (select-keys warm [:cached :fetched])))
        (testing "and the concatenation is the records in order"
          (is (= "UGRD/850 mbVGRD/850 mbUGRD/925 mb"
                 (String. ^bytes (:bytes warm))))
          (is (= (seq (:bytes cold)) (seq (:bytes warm)))))))))

(deftest an-empty-selection-asks-for-nothing
  (let [calls (atom [])]
    (with-redefs [fetch/records (stub calls)]
      (is (= [] (cache/records url [] {:root (tmp-root)})))
      (is (empty? @calls)))))

(deftest the-index-is-cached-as-text
  ;; The largest per-hour cost before it was cached, and the least deserving:
  ;; a few hundred kilobytes of text that never changes once published, measured
  ;; at 468 ms over HTTP against 224 ms to decode the data it describes.
  (let [root (tmp-root)
        calls (atom 0)
        text "0:0:d=2021070112:UGRD:850 mb:anl:\n1:625000:d=2021070112:VGRD:850 mb:anl:\n"]
    (with-redefs [slurp (fn [src & _]
                          (if (string? src)
                            (do (swap! calls inc) text)
                            (slurp src)))]
      (let [cold (cache/index url {:root root})]
        (is (= 2 (count cold)))
        (is (= 1 @calls) "fetched once")
        (is (= "UGRD" (:parameter (first cold))))))
    ;; A second call must not fetch, and must not need the stub either.
    (let [warm (cache/index url {:root root})]
      (is (= 2 (count warm)))
      (is (= "VGRD" (:parameter (second warm)))))
    (testing "and no-cache? bypasses it"
      (let [n (atom 0)]
        (with-redefs [slurp (fn [src & _]
                              (if (string? src) (do (swap! n inc) text) (slurp src)))]
          (cache/index url {:root root :no-cache? true})
          (is (= 1 @n)))))))

(deftest the-index-cache-path-sits-beside-the-records
  (let [f (cache/index-file "/r" url)]
    (is (re-find #"hrrr.20210701" (str f)))
    (is (re-find #"\.idx-cache$" (str f)))))
