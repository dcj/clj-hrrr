(ns hrrr.cache-test
  "The record cache, against the committed fixture and a stub fetcher.

   NO NETWORK. The cache's job is to return exactly what the fetcher would and
   to call it only for what is missing, and both are testable by substituting
   the fetcher and counting its calls. A test that reached NOAA would measure
   NOAA."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hrrr.cache :as cache]
            [hrrr.fetch :as fetch]))

(defn- tmp-root []
  (str (System/getProperty "java.io.tmpdir") "/hrrr-cache-test-"
       (Long/toString (System/nanoTime) 36)))

(def ^:private sel
  [{:parameter "UGRD" :level "850 mb" :forecast "anl" :offset 0 :length 10}
   {:parameter "VGRD" :level "850 mb" :forecast "anl" :offset 10 :length 10}
   {:parameter "UGRD" :level "925 mb" :forecast "anl" :offset 20 :length 10}])

(defn- cached-dates-of [root] (cache/cached-dates root))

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

(deftest a-date-is-flushed-and-the-rest-is-left-alone
  (let [root (tmp-root)
        other "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.20210702/conus/hrrr.t00z.wrfprsf00.grib2"]
    ;; Two dates in the cache, because the point of a per-date flush is that it
    ;; takes one date: a local day spans two UTC dates and consecutive local
    ;; days SHARE one, so a flush that took everything would delete what the
    ;; next day needs.
    (with-redefs [fetch/records (fn [_ sel _] (mapv #(assoc % :bytes (byte-array 32)) sel))]
      (cache/records url sel {:root root})
      (cache/records other sel {:root root}))
    (is (.isDirectory (cache/date-dir root "20210701")))
    (is (.isDirectory (cache/date-dir root "20210702")))
    (let [r (cache/flush-date! root "20210701")]
      (is (:existed r))
      (is (pos? (:freed r)))
      (is (not (.exists (cache/date-dir root "20210701"))) "the flushed date is gone")
      (is (.isDirectory (cache/date-dir root "20210702")) "the other date is untouched"))
    (testing "flushing a date that was never cached is not an error"
      (let [r (cache/flush-date! root "20201231")]
        (is (= 0 (:freed r)))
        (is (false? (:existed r)))))
    (testing "the date may be written with dashes"
      (is (= (str (cache/date-dir root "20210702")) (str (cache/date-dir root "2021-07-02")))))))

(deftest flushing-refuses-anything-that-is-not-a-date
  ;; A recursive delete driven by a string that arrived from somewhere else.
  ;; `safe` already strips a `..` or a leading slash to nothing, so traversal
  ;; cannot escape the root by construction; what it cannot do is tell a
  ;; malformed date from a date, and quietly deleting `<root>/hrrr.` instead of
  ;; what the caller meant is the kind of success that hides a bug. So the
  ;; guard is the DATE FORMAT, not the path.
  (let [root (tmp-root)]
    (doseq [bad ["" ".." "../.." "/" "/etc" "2021-7-1" "202107011" "hrrr.20210701"
                 "20210701; rm -rf /" nil]]
      (is (thrown? clojure.lang.ExceptionInfo (cache/flush-date! root bad))
          (str "must refuse " (pr-str bad))))
    (testing "and accepts the two spellings of a real date"
      (is (= "20210701" (:date (cache/flush-date! root "20210701"))))
      (is (= "20210701" (:date (cache/flush-date! root "2021-07-01")))))))

(deftest the-window-rolls-and-evicts-the-oldest-dates
  (let [root (tmp-root)
        base "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.%s/conus/hrrr.t00z.wrfprsf00.grib2"]
    (with-redefs [fetch/records (fn [_ s _] (mapv #(assoc % :bytes (byte-array 64)) s))]
      (doseq [d ["20210701" "20210702" "20210703" "20210704" "20210705"]]
        (cache/records (format base d) sel {:root root})))
    (is (= ["20210701" "20210702" "20210703" "20210704" "20210705"]
           (cache/cached-dates root)))
    (let [r (cache/retain-recent! root 3)]
      (is (= ["20210703" "20210704" "20210705"] (:kept r)))
      (is (= ["20210701" "20210702"] (:flushed r)) "the OLDEST go, by date not by access")
      (is (pos? (:freed r)))
      (is (= ["20210703" "20210704" "20210705"] (cached-dates-of root))))
    (testing "running it again is a no-op"
      (let [r (cache/retain-recent! root 3)]
        (is (empty? (:flushed r)))
        (is (zero? (:freed r)))))
    (testing "a window wider than the cache keeps everything"
      (is (empty? (:flushed (cache/retain-recent! root 10)))))
    (testing "a window of zero or less is refused rather than deleting everything"
      (doseq [bad [0 -1 nil 2.5]]
        (is (thrown? clojure.lang.ExceptionInfo (cache/retain-recent! root bad)))))))

(deftest the-window-reads-the-disk-so-it-collects-an-abandoned-run
  ;; Eviction is by what is present, not by what this process fetched, so a
  ;; date left behind by a run that was killed is collected by the next one.
  (let [root (tmp-root)]
    (doseq [d ["20200101" "20210704" "20210705"]]
      (.mkdirs (io/file (cache/date-dir root d) "conus")))
    (is (= ["20200101" "20210704" "20210705"] (cache/cached-dates root)))
    (let [r (cache/retain-recent! root 2)]
      (is (= ["20200101"] (:flushed r)) "the stray from an earlier run"))))

(deftest indexes-can-be-kept-across-a-flush
  (let [root (tmp-root)
        text "0:0:d=2021070112:UGRD:850 mb:anl:\n"]
    (with-redefs [fetch/records (fn [_ sel _] (mapv #(assoc % :bytes (byte-array 4096)) sel))
                  slurp (fn [src & _] (if (string? src) text (slurp src)))]
      (cache/records url sel {:root root})
      (cache/index (str url ".idx") {:root root}))
    (let [r (cache/flush-date! root "20210701" {:keep-indexes? true})]
      (is (pos? (:freed r)))
      (is (seq (filter #(str/ends-with? (.getName ^java.io.File %) ".idx-cache")
                       (file-seq (cache/date-dir root "20210701"))))
          "the index survives")
      (is (empty? (filter #(and (.isFile ^java.io.File %)
                                (str/ends-with? (.getName ^java.io.File %) ".grib2"))
                          (file-seq (cache/date-dir root "20210701"))))
          "the records do not"))))

(deftest a-symlinked-date-directory-is-removed-and-its-target-is-not
  ;; The failure this guards: Files/walk does not follow links, but
  ;; File.isDirectory and File.listFiles do, so a date directory that is a link
  ;; took the branch sparing a non-empty directory and was reported flushed
  ;; while nothing was deleted. It then came back in cached-dates on every
  ;; later date for the length of the backfill.
  (let [root (tmp-root)
        elsewhere (io/file (tmp-root) "moved")
        payload (io/file elsewhere "conus" "keep.grib2")]
    (.mkdirs (io/file payload ".."))
    (spit payload "bytes that must survive")
    (.mkdirs (io/file root))
    (java.nio.file.Files/createSymbolicLink
     (.toPath (cache/date-dir root "20210701")) (.toPath elsewhere)
     (into-array java.nio.file.attribute.FileAttribute []))
    (is (= ["20210701"] (cache/cached-dates root)) "the link looks like a date")
    (let [r (cache/flush-date! root "20210701")]
      (is (= 1 (:deleted r)) "the link itself is removed")
      (is (empty? (cache/cached-dates root)) "and does not come back")
      (is (.isFile payload) "while what it pointed at is untouched")
      (is (= "bytes that must survive" (slurp payload))))))

(deftest a-symlink-inside-a-date-does-not-strand-the-directory
  (let [root (tmp-root)
        target (io/file (tmp-root) "target.grib2")
        dir (io/file (cache/date-dir root "20210701") "conus")]
    (spit (doto target (-> .getParentFile .mkdirs)) "elsewhere")
    (.mkdirs dir)
    (spit (io/file dir "real.grib2") "0123456789")
    (java.nio.file.Files/createSymbolicLink
     (.toPath (io/file dir "linked.grib2")) (.toPath target)
     (into-array java.nio.file.attribute.FileAttribute []))
    (cache/flush-date! root "20210701")
    (is (not (.exists (cache/date-dir root "20210701")))
        "the date directory goes, link and all")
    (is (.isFile target) "the file behind the link stays")))

(deftest the-window-keeps-what-is-near-the-work-not-what-is-newest
  ;; retain-recent! inverts when a backfill processes dates OLDER than stale
  ;; entries: it kept the 2023 dates and deleted the 2018 ones just fetched, so
  ;; every date re-downloaded. retain-near! anchors on the date being processed.
  (let [root (tmp-root)]
    (doseq [d ["20180601" "20180602" "20180603" "20230902" "20230903" "20230904"]]
      (.mkdirs (io/file (cache/date-dir root d) "conus")))
    (testing "retain-recent! keeps the newest, which is the bug"
      (let [r (cache/retain-recent! root 3)]
        (is (= ["20230902" "20230903" "20230904"] (:kept r)))
        (is (= ["20180601" "20180602" "20180603"] (:flushed r)))))
    ;; rebuild and do it the right way round
    (doseq [d ["20180601" "20180602" "20180603"] ]
      (.mkdirs (io/file (cache/date-dir root d) "conus")))
    (testing "retain-near! anchored on the work keeps the work"
      (let [r (cache/retain-near! root "20180602" 3)]
        (is (= ["20180601" "20180602" "20180603"] (:kept r)))
        (is (= ["20230902" "20230903" "20230904"] (:flushed r)))))))

(deftest retain-near-matches-retain-recent-on-a-forward-walk
  ;; The case retain-recent! was written for: the two must agree there.
  (let [root (tmp-root)]
    (doseq [d ["20210701" "20210702" "20210703" "20210704" "20210705"]]
      (.mkdirs (io/file (cache/date-dir root d) "conus")))
    (is (= ["20210703" "20210704" "20210705"]
           (:kept (cache/retain-near! root "20210704" 3))))
    (testing "and a positive window is still required"
      (doseq [bad [0 -1 nil 2.5]]
        (is (thrown? clojure.lang.ExceptionInfo (cache/retain-near! root "20210704" bad)))))))
