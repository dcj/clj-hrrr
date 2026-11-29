(ns hrrr.s3
  "Where HRRR lives in the NOAA Open Data bucket, and what it is called.

   The layout is simple and entirely undocumented in any one place, which is
   the reason for this namespace: knowing that an analysis for noon UTC on the
   first of March 2020 over the continental United States, with winds aloft, is

     hrrr.20200301/conus/hrrr.t12z.wrfprsf00.grib2

   is the first thing every consumer has to work out for itself.

   Verified against the live bucket: present for 2014-08-01 through the current
   day, so this is a permanent archive and not a rolling window, which is what
   makes fetching on demand and discarding afterwards a sound strategy."
  (:require [clojure.string :as str]))

(def bucket-url
  "The NOAA Open Data bucket, public and unauthenticated."
  "https://noaa-hrrr-bdp-pds.s3.amazonaws.com")

(def products
  "The HRRR products, and what each is for.

   `:wrfprs` is the one to want for anything above the surface: pressure levels
   from 1000 to 50 mb, so winds and temperature aloft. It is also the largest,
   around 400 MB a file, which is why `hrrr.fetch` subsets rather than
   downloads."
  {:wrfprs {:suffix "wrfprs" :label "pressure levels, 1000 to 50 mb"
            :approx-size-mb 400}
   :wrfnat {:suffix "wrfnat" :label "native model levels"
            :approx-size-mb 500}
   :wrfsfc {:suffix "wrfsfc" :label "surface and 2 m"
            :approx-size-mb 130}
   :wrfsubh {:suffix "wrfsubh" :label "sub-hourly surface"
             :approx-size-mb 100}})

(defn- two [n] (format "%02d" (long n)))

(defn key-for
  "The bucket key for one HRRR file.

   `cycle-hour` is the model run's UTC hour, 0 to 23. `forecast-hour` is hours
   ahead of it, where 0 is the analysis: for a wind field at a past moment the
   analysis is what you want, since a forecast is a prediction of a time that
   has already happened."
  [{:keys [date domain product cycle-hour forecast-hour]
    :or {domain :conus product :wrfprs forecast-hour 0}}]
  (let [{:keys [suffix]} (or (get products product)
                             (throw (ex-info "no such HRRR product"
                                             {:product product
                                              :known (vec (sort (keys products)))})))
        ymd (str/replace (str date) #"-" "")]
    (when-not (re-matches #"\d{8}" ymd)
      (throw (ex-info "date must be yyyy-mm-dd or yyyymmdd" {:date date})))
    (format "hrrr.%s/%s/hrrr.t%sz.%sf%s.grib2"
            ymd (name domain) (two cycle-hour) suffix (two forecast-hour))))

(defn url-for
  "The full URL for one HRRR file."
  [opts]
  (str bucket-url "/" (key-for opts)))

(defn index-url-for
  "The URL of a file's GRIB index.

   The index is what makes a subset possible: a few kilobytes listing every
   record's byte offset, so a consumer can ask for three fields out of four
   hundred megabytes."
  [opts]
  (str (url-for opts) ".idx"))
