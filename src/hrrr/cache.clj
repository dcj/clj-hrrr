(ns hrrr.cache
  "A disk cache of GRIB2 records, so an hour is downloaded once.

   WHY IT PAYS, and it is not about one query being slow. A consumer processing
   many monitor-days asks for the same analysis hours repeatedly: the wind at
   10Z on a given date is the same wind for every monitor and every re-run, and
   a day of HRRR is some tens of megabytes fetched from NOAA's bucket each
   time. Caching turns the second monitor of a day, and every later re-run of
   it, into local reads.

   PER RECORD, NOT PER REQUEST, which is what makes the hit rate high. Two
   consumers of one hour rarely want the same SET of levels, because the levels
   wanted depend on what flew; they do want the same individual records. So a
   selection is split into what is cached and what is not, only the misses are
   fetched, and the result is assembled from both.

   READABLE ON DISK rather than hashed, because a cache of tens of gigabytes is
   something a person eventually has to prune:

     <root>/hrrr.20210701/conus/hrrr.t10z.wrfprsf00.grib2/UGRD_850-mb.grib2

   ATOMIC WRITES, via a temporary file and a rename, so an interrupted run
   leaves no truncated record that a later run would read as complete. A
   truncated GRIB2 record decodes to something; it does not announce itself.

   `HRRR_CACHE` sets the root. Eviction is the CALLER'S to ask for, through
   `retain-recent!`, and never happens on its own: a cache that deleted things
   while a backfill was reading them would be worse than one that fills a disk
   visibly. The layout puts the date at the top so a date's worth comes out in
   one operation, by hand or by that function."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hrrr.fetch :as fetch]
            [hrrr.index :as index])
  (:import (java.nio.file AtomicMoveNotSupportedException Files StandardCopyOption)
           (java.nio.file.attribute FileAttribute)))

(def default-root
  "Where records are cached. `HRRR_CACHE`, or a directory under the user's home.

   Not /tmp by default: a backfill's cache is worth keeping across a reboot,
   and /tmp on many systems is not."
  (or (System/getenv "HRRR_CACHE")
      (str (System/getProperty "user.home") "/.cache/hrrr")))

(defn- safe
  "One path segment, with anything that is not a path character removed."
  [s]
  (-> (str s)
      (str/replace #"[^A-Za-z0-9._-]+" "-")
      (str/replace #"^-+|-+$" "")))

(defn record-file
  "Where one index record of one file is cached.

   Keyed by the SOURCE PATH and the record's own parameter, level and forecast,
   not by its byte offset. Offsets shift when NOAA regenerates a file, and a
   cache keyed on them would silently miss rather than being wrong, which is the
   better failure but a wasteful one. Parameter and level identify the same
   physical field whatever the offsets are."
  ^java.io.File [root url {:keys [parameter level forecast]}]
  (let [path (-> (str url)
                 (str/replace #"^https?://[^/]+/" "")
                 (str/split #"/"))
        dir (apply io/file root (map safe path))]
    (io/file dir (str (safe parameter) "_" (safe level)
                      (when forecast (str "_" (safe forecast)))
                      ".grib2"))))

(defn- read-file ^bytes [^java.io.File f]
  (let [n (.length f)
        b (byte-array n)]
    (with-open [in (io/input-stream f)]
      (loop [off 0]
        (when (< off n)
          (let [r (.read in b off (- n off))]
            (when (pos? r) (recur (+ off r)))))))
    b))

(defn- write-file!
  "Write `bytes` to `f` atomically, creating parents.

   Temporary file then rename, so a run killed mid-write leaves no truncated
   record. A truncated GRIB2 record still decodes to something, which is the
   failure worth preventing rather than detecting."
  [^java.io.File f ^bytes bs]
  (.mkdirs (.getParentFile f))
  (let [tmp (Files/createTempFile (.toPath (.getParentFile f)) "." ".part"
                                  (make-array FileAttribute 0))]
    (Files/write tmp bs (make-array java.nio.file.OpenOption 0))
    (try
      (Files/move tmp (.toPath f)
                  (into-array java.nio.file.CopyOption
                              [StandardCopyOption/ATOMIC_MOVE
                               StandardCopyOption/REPLACE_EXISTING]))
      (catch AtomicMoveNotSupportedException _
        (Files/move tmp (.toPath f)
                    (into-array java.nio.file.CopyOption
                                [StandardCopyOption/REPLACE_EXISTING]))))))

(defn index-file
  "Where one file's index is cached."
  ^java.io.File [root url]
  (let [path (-> (str url)
                 (str/replace #"^https?://[^/]+/" "")
                 (str/split #"/"))]
    (apply io/file root (concat (butlast (map safe path))
                                [(str (safe (last path)) ".idx-cache")]))))

(defn index
  "`hrrr.index/fetch`, cached on disk.

   THE LARGEST PER-HOUR COST BEFORE THIS, and the least deserving of it. The
   index is a few hundred kilobytes of text listing a file's records, it never
   changes once the file is published, and fetching it over HTTP measured 468 ms
   against 224 ms to decode the data it describes and 6 ms to read those bytes
   from the record cache. A consumer processing 24 analysis hours paid eleven
   seconds to re-download text it already had.

   Cached as the raw index text rather than as parsed records, because parsing
   708 records measures as 0 ms and text survives a change to the parser."
  [url {:keys [root no-cache?]}]
  (if no-cache?
    (index/fetch url)
    (let [f (index-file (or root default-root) url)]
      (if (.isFile f)
        (index/parse (slurp f))
        (let [text (slurp url)]
          (write-file! f (.getBytes text "UTF-8"))
          (index/parse text))))))

(defn records
  "`hrrr.fetch/records`, reading what is cached and caching what is not.

   Returns the same shape: the selected records with `:bytes`, in the order
   given, plus `:cached?` saying where each came from so a caller can report a
   hit rate rather than guess at one.

   `:root` overrides the cache directory; `:no-cache? true` bypasses it
   entirely, which is how a caller verifies that the cache returns what the
   network would.

   PAIRED BY POSITION, not by key. `fetch/records` returns its results in the
   order given, which is the only thing that pairs them with what was asked
   for: the returned maps are the index records, and an earlier version keyed
   them by the cache path it had just stripped off, so every key was nil and
   every byte array came back empty."
  [url selected {:keys [root no-cache?] :as opts}]
  (cond
    ;; Nothing asked for, so nothing is asked of anyone. fetch/records
    ;; short-circuits too, but a cache that calls out to learn that is a cache
    ;; with a surprising trace.
    (empty? selected) []
    no-cache? (mapv #(assoc % :cached? false) (fetch/records url selected opts))
    :else
    (let [root (or root default-root)
          files (mapv #(record-file root url %) selected)
          cached? (mapv #(.isFile ^java.io.File %) files)
          miss-idx (vec (keep-indexed (fn [i c] (when-not c i)) cached?))
          fetched (when (seq miss-idx)
                    (fetch/records url (mapv selected miss-idx) opts))
          ;; Written before anything is assembled, so an interrupted assembly
          ;; still leaves the bytes cached for the next run.
          _ (doseq [[i r] (map vector miss-idx fetched)]
              (write-file! (nth files i) (:bytes r)))
          by-idx (into {} (map vector miss-idx fetched))]
      (mapv (fn [i]
              (let [r (nth selected i)]
                (if (nth cached? i)
                  (assoc r :bytes (read-file (nth files i)) :cached? true)
                  (assoc r :bytes (:bytes (get by-idx i)) :cached? false))))
            (range (count selected))))))

(defn concatenated
  "`hrrr.fetch/concatenated` through the cache.

   Returns `{:bytes b :cached n :fetched n}` rather than a bare array, because a
   caller that cannot see its hit rate cannot tell a working cache from a
   missing one."
  [url selected opts]
  (let [rs (records url selected opts)
        parts (map :bytes rs)
        total (reduce + 0 (map alength ^bytes parts))
        out (byte-array total)]
    (loop [at 0 [^bytes p & more] parts]
      (if p
        (do (System/arraycopy p 0 out at (alength p))
            (recur (+ at (alength p)) more))
        {:bytes out
         :cached (count (filter :cached? rs))
         :fetched (count (remove :cached? rs))}))))

(def ^:private date-pattern #"\d{8}")

(defn- date-key
  "One HRRR date as the eight digits the layout uses, or a refusal.

   VALIDATED, BECAUSE THIS NAMES A DIRECTORY THAT GETS DELETED. `safe` already
   strips a `..` or a leading slash to nothing, so a traversal cannot escape the
   root by construction; what it cannot do is tell the difference between a
   malformed date and a date, and silently flushing `<root>/hrrr.` instead of
   what the caller meant is the kind of success that hides a bug. Eight digits
   or an exception."
  [date]
  (let [d (str/replace (str date) #"-" "")]
    (when-not (re-matches date-pattern d)
      (throw (ex-info "not an HRRR date" {:date date :expected "YYYYMMDD or YYYY-MM-DD"})))
    d))

(defn date-dir
  "The directory holding one HRRR date's cached records and indexes.

   The layout puts the date at the top, which is what makes a date's worth of
   cache removable in one operation: `<root>/hrrr.20210701/conus/...`."
  ^java.io.File [root date]
  (io/file (or root default-root) (str "hrrr." (date-key date))))

(defn cached-dates
  "The HRRR dates present in the cache, oldest first.

   Read from the directory names rather than tracked, so it is correct after a
   crash, after a hand-pruning, and across separate runs that know nothing of
   each other."
  [root]
  (let [r (io/file (or root default-root))]
    (if-not (.isDirectory r)
      []
      (->> (.listFiles r)
           (keep (fn [^java.io.File f]
                   (when (.isDirectory f)
                     (second (re-matches #"hrrr\.(\d{8})" (.getName f))))))
           sort
           vec))))

(defn- delete-under!
  "Delete a directory's contents and itself, optionally sparing the indexes.

   Walks with `Files/walk` and deletes only what is inside, so a symlink planted
   in the cache cannot redirect the delete outside it."
  [^java.io.File target keep-indexes?]
  (let [freed (atom 0) deleted (atom 0)]
    (with-open [walk (Files/walk (.toPath target)
                                 (into-array java.nio.file.FileVisitOption []))]
      (doseq [^java.nio.file.Path p (reverse (doall (iterator-seq (.iterator walk))))
              :let [f (.toFile p)]]
        (cond
          (and keep-indexes? (str/ends-with? (.getName f) ".idx-cache")) nil
          ;; A SYMLINK IS DELETED AS A LEAF, before the directory test below.
          ;; `Files/walk` does not follow links, so a link is visited once and
          ;; never descended, but `File.isDirectory` and `File.listFiles` DO
          ;; follow it: a date directory that is a link to another disk looked
          ;; like a non-empty directory, took the branch that spares a
          ;; directory holding a kept index, and was reported flushed while
          ;; nothing was deleted and every byte stayed where it was. It then
          ;; reappeared in `cached-dates` and was re-reported on every later
          ;; date for the length of the backfill. Removing a link never touches
          ;; what it points at, which is the behaviour wanted here: the cache
          ;; gives up its own entry and leaves another disk's files alone.
          ;;
          ;; `:freed` stays 0 for a link, because `.length` on one resolves to
          ;; the target and those bytes are not freed.
          (Files/isSymbolicLink p) (when (.delete f) (swap! deleted inc))
          ;; A directory still holding a kept index stays.
          (and (.isDirectory f) (seq (.listFiles f))) nil
          :else (let [n (if (.isDirectory f) 0 (.length f))]
                  (when (.delete f) (swap! freed + n) (swap! deleted inc))))))
    {:freed @freed :deleted @deleted}))

(defn flush-date!
  "Delete one HRRR date's cached records, returning the bytes freed.

   WHY THE LIBRARY OWNS THIS rather than the consumer running a recursive
   delete: the consumer knows it is finished with a date, and this namespace
   knows which directory that means. A caller computing the path itself would
   encode this layout a second time, and the thing it would be computing is an
   argument to a recursive delete.

   Prefer `retain-recent!` for a backfill. Flushing an individual date needs the
   caller to know that no later work wants it, and that is a harder thing to
   know than it looks: an analysis day in a local zone spans TWO HRRR dates and
   consecutive local days SHARE one, so flushing yesterday's date by name
   discards records today still wants."
  ([root date] (flush-date! root date {}))
  ([root date {:keys [keep-indexes?]}]
   (let [target (date-dir root date)]
     (if-not (.isDirectory target)
       {:freed 0 :deleted 0 :date (date-key date) :existed false}
       (assoc (delete-under! target keep-indexes?)
              :date (date-key date) :existed true)))))

(defn retain-recent!
  "Keep the `n` most recent HRRR dates in the cache and delete the rest.

   A ROLLING WINDOW, which is the right shape for a backfill walking dates in
   order and the reason to prefer it over flushing a date by name. An analysis
   day in a local zone spans two HRRR dates, and consecutive local days share
   one: local 2021-07-01 in Los Angeles reads from `20210701` and `20210702`,
   and local 2021-07-02 reads from `20210702` and `20210703`. So \"delete the
   date I just finished\" deletes records the next day wants, while a window of
   two or more keeps the shared date by construction and needs no reasoning
   about what is still wanted.

   IT IS NOT AN LRU, and the difference matters here. Eviction is by DATE, not
   by when a file was last touched, because the consumer walks dates in order:
   the oldest date is the one that will not be asked for again, and recency of
   access would keep whatever a stray out-of-order query happened to touch.

   BY WHAT IS ON DISK, not by what this process fetched, so it also collects
   what an earlier run abandoned when it was killed.

   Returns `{:kept [...] :flushed [...] :freed n}`."
  ([root n] (retain-recent! root n {}))
  ([root n {:keys [keep-indexes?]}]
   (when-not (and (integer? n) (pos? n))
     (throw (ex-info "the window must be a positive number of dates" {:n n})))
   (let [dates (cached-dates root)
         kept (set (take-last n dates))
         doomed (remove kept dates)
         results (mapv #(flush-date! root % {:keep-indexes? keep-indexes?}) doomed)]
     {:kept (vec (sort kept))
      :flushed (vec doomed)
      :freed (reduce + 0 (map :freed results))
      :deleted (reduce + 0 (map :deleted results))})))

(defn retain-near!
  "Keep the cached dates NEAREST `anchor`, up to `n`, and delete the rest.

   WHY `retain-recent!` IS WRONG FOR A BACKFILL OF OLD DATES, which is what it
   was written for and does not do. It keeps the n most recent dates by absolute
   date, on the reasoning that a consumer walking dates in order will not ask
   for the oldest again. That reasoning holds only while the dates being
   processed are the newest in the cache. Backfilling 2018 with 2023 entries
   left over from an earlier run, every call keeps the 2023 dates and deletes
   the 2018 ones just fetched:

     cache: kept [20230902 20230903 20230904], flushed [20180602 20180603 20180604]

   so each date re-downloaded its whole 672 records from NOAA, with the window
   working exactly against the cache it exists to bound.

   NEAREST TO THE ANCHOR, therefore, where the anchor is the date being
   processed. That is the same thing as `retain-recent!` whenever the walk is at
   the newest dates in the cache, and it is right in the case `retain-recent!`
   inverts. Distance is on the date string, which is zero-padded and so orders
   and subtracts correctly as an integer.

   Returns `{:kept [...] :flushed [...] :freed n :deleted n}`."
  ([root anchor n] (retain-near! root anchor n {}))
  ([root anchor n {:keys [keep-indexes?]}]
   (when-not (and (integer? n) (pos? n))
     (throw (ex-info "the window must be a positive number of dates" {:n n})))
   (let [a (Long/parseLong (date-key anchor))
         dates (cached-dates root)
         kept (set (take n (sort-by (fn [d] (Math/abs (- (Long/parseLong d) a))) dates)))
         doomed (remove kept dates)
         results (mapv #(flush-date! root % {:keep-indexes? keep-indexes?}) doomed)]
     {:kept (vec (sort kept))
      :flushed (vec doomed)
      :freed (reduce + 0 (map :freed results))
      :deleted (reduce + 0 (map :deleted results))})))
