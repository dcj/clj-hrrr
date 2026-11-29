(ns hrrr.index
  "A GRIB file's index: what is in it, and at which bytes.

   Every HRRR file has a `.idx` beside it, a few kilobytes of colon-separated
   lines:

     7:2736603:d=2020030112:UGRD:50 mb:anl:

   which is record 7, starting at byte 2736603, the eastward wind component at
   50 mb, from the analysis. A record's LENGTH is not in the file: it is the
   distance to the next record's offset, and the last record runs to the end.
   Deriving that is the first thing this namespace does, because every consumer
   needs it and getting it wrong truncates a record silently.

   This is what makes a subset possible. A pressure-level file is around 400 MB
   and a consumer usually wants three fields at a few levels, which is tens of
   kilobytes."
  (:require [clojure.string :as str]))

(defn parse
  "Parse `.idx` text into records, each with its byte range.

   Returns a vector of maps with `:record`, `:offset`, `:length`, `:end`,
   `:run`, `:parameter`, `:level` and `:forecast`. `:length` is nil for the
   final record, whose end is the end of the file, which a byte-range request
   expresses as an open range."
  [idx-text]
  (let [rows (->> (str/split-lines (str idx-text))
                  (remove str/blank?)
                  (mapv (fn [line]
                          (let [[n off run param level fcst] (str/split line #":")]
                            {:record (parse-long n)
                             :offset (parse-long off)
                             :run (some-> run (str/replace #"^d=" ""))
                             :parameter param
                             :level level
                             :forecast fcst}))))]
    (mapv (fn [r nxt]
            (assoc r
                   :length (when nxt (- (long (:offset nxt)) (long (:offset r))))
                   :end (when nxt (dec (long (:offset nxt))))))
          rows
          (concat (rest rows) [nil]))))

(defn fetch
  "Fetch and parse the index for a file. `url` comes from `hrrr.s3/index-url-for`."
  [url]
  (parse (slurp url)))

(defn select
  "Records matching every supplied criterion.

   `:parameter` and `:level` take a string, a set of strings, or a predicate,
   so a caller can ask for one field, several, or anything matching a rule:

     (select idx {:parameter #{\"UGRD\" \"VGRD\"}
                  :level #(re-matches #\"\\d+ mb\" %)})

   Criteria are AND-ed. An unmatched criterion yields nothing rather than
   everything, which is the safer way round: a typo in a parameter name should
   return no records, not four hundred megabytes of them."
  [records {:keys [parameter level forecast]}]
  (let [matches? (fn [crit v]
                   (cond (nil? crit) true
                         (set? crit) (contains? crit v)
                         (fn? crit) (boolean (crit v))
                         :else (= crit v)))]
    (filterv #(and (matches? parameter (:parameter %))
                   (matches? level (:level %))
                   (matches? forecast (:forecast %)))
             records)))

(defn pressure-levels
  "The pressure levels present, in millibars, ascending.

   HRRR's pressure-level product carries 1000 to 50 mb, and which levels exist
   is a property of the file rather than something to assume."
  [records]
  (->> records
       (keep #(some-> (re-matches #"(\d+) mb" (str (:level %))) second parse-long))
       distinct sort vec))

(defn byte-range
  "A record's range as an HTTP Range value, open-ended for the final record."
  ^String [{:keys [offset end]}]
  (if end (str offset "-" end) (str offset "-")))

(defn total-bytes
  "How many bytes a selection will transfer, for a caller sizing a job.

   Nil when the selection includes the final record, whose length the index
   does not give."
  [records]
  (when (every? :length records)
    (reduce + 0 (map :length records))))
