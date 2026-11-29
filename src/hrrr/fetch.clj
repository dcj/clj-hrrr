(ns hrrr.fetch
  "Fetch selected GRIB records by byte range.

   The reason this library exists in one sentence: a pressure-level HRRR file
   is around 400 MB, a consumer wants a few fields, and the index says exactly
   which bytes those are. Measured against the live bucket, 39 records covering
   wind and temperature from 1000 to 700 mb fetch 12-way in about five seconds,
   which is a few tens of megabytes rather than four hundred.

   RETRIEVE, USE, DISCARD. The archive is permanent, present from 2014 through
   the current day, so nothing needs keeping: a consumer fetches what it needs,
   extracts its values, and lets the bytes go. Peak storage is one record.

   No HTTP client dependency. `java.net.http`, in the JDK since 11, does
   ranged GETs and concurrency perfectly well, and a library whose job is to
   avoid downloading things should not oblige its consumers to take a
   downloader."
  (:require [hrrr.index :as index])
  (:import (java.net URI)
           (java.net.http HttpClient HttpClient$Redirect HttpRequest
                          HttpResponse$BodyHandlers)
           (java.time Duration)
           (java.util.concurrent Executors TimeUnit)))

(def ^:private client
  (delay (-> (HttpClient/newBuilder)
             (.connectTimeout (Duration/ofSeconds 30))
             (.followRedirects HttpClient$Redirect/NORMAL)
             (.build))))

(defn- get-range
  "One ranged GET, returning bytes."
  ^bytes [^String url ^String range user-agent]
  (let [req (-> (HttpRequest/newBuilder (URI/create url))
                (.header "Range" (str "bytes=" range))
                (.header "User-Agent" user-agent)
                (.timeout (Duration/ofSeconds 120))
                (.GET)
                (.build))
        resp (.send ^HttpClient @client req (HttpResponse$BodyHandlers/ofByteArray))
        status (.statusCode resp)]
    (when-not (#{200 206} status)
      (throw (ex-info "HRRR range request failed"
                      {:url url :range range :status status})))
    (.body resp)))

(defn records
  "Fetch `selected` index records from `url`, concurrently.

   Returns a vector of maps, each the index record with `:bytes` added, in the
   order given rather than the order they arrived, so that a caller can pair
   them with what it asked for.

   `:concurrency` defaults to 12, which is what the measurement above used; the
   bucket handles more, and the limit worth respecting is the consumer's own
   bandwidth. `:user-agent` identifies the caller to NOAA and should name the
   application rather than a person."
  [url selected {:keys [concurrency user-agent]
                 :or {concurrency 12 user-agent "clj-hrrr"}}]
  (if (empty? selected)
    []
    (let [pool (Executors/newFixedThreadPool (min (long concurrency) (count selected)))]
      (try
        (let [futures (mapv (fn [r]
                              (.submit pool
                                       ^Callable
                                       (fn [] (assoc r :bytes
                                                     (get-range url (index/byte-range r)
                                                                user-agent)))))
                            selected)]
          (mapv #(.get ^java.util.concurrent.Future %) futures))
        (finally
          (.shutdown pool)
          (.awaitTermination pool 5 TimeUnit/SECONDS))))))

(defn concatenated
  "Fetch `selected` and concatenate them into one GRIB2 byte array.

   A GRIB2 file is a concatenation of self-describing messages, so the result
   is itself a valid GRIB2 file containing exactly the records asked for. That
   is what makes a subset usable by any GRIB reader without it needing to know
   a subset happened."
  ^bytes [url selected opts]
  (let [parts (map :bytes (records url selected opts))
        total (reduce + 0 (map alength ^bytes parts))
        out (byte-array total)]
    (loop [at 0 [^bytes p & more] parts]
      (if p
        (do (System/arraycopy p 0 out at (alength p))
            (recur (+ at (alength p)) more))
        out))))
