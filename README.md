# com.dcj/clj-hrrr

[![Clojars Project](https://img.shields.io/clojars/v/com.dcj/clj-hrrr.svg)](https://clojars.org/com.dcj/clj-hrrr)
[![md-docs](https://img.shields.io/badge/md--docs-included-green)](https://github.com/dcj/codox-md)
[![build-provenance](https://img.shields.io/badge/build--provenance-included-blue)](https://github.com/dcj/build-provenance)

Clojure access to NOAA's High-Resolution Rapid Refresh: S3 discovery, GRIB index parsing, byte-range subset fetch, and Lambert Conformal lat/lon to grid conversion.

A pressure-level HRRR file is about 400 MB and a consumer usually wants three fields at a few levels. The index beside each file says which bytes those are, so a subset is tens of kilobytes. This library is the arithmetic between those two facts.

## Install

```clojure
{:deps {com.dcj/clj-hrrr {:mvn/version "0.1.0"}}}
```

The core is pure Clojure. GRIB2 decoding needs NetCDF-Java, which only `hrrr.decode` uses, so it is an opt-in alias rather than a dependency:

```clojure
:aliases {:grib {:extra-deps {edu.ucar/grib {:mvn/version "5.5.3"}}}}
```

## Usage

```clojure
(require '[hrrr.s3 :as s3] '[hrrr.index :as index] '[hrrr.fetch :as fetch]
         '[hrrr.grid :as grid])

;; Which cell covers a point? Fractional, so an interpolator keeps what it needs.
(grid/lat-lon->ij :conus 37.450204 -122.143786)
;; => [182.513 586.709]

;; A point HRRR does not cover throws rather than returning a number from
;; somewhere else.
(grid/lat-lon->ij :conus 51.47 -0.4543)
;; => ExceptionInfo: point is outside the HRRR CONUS 3 km domain

;; Wind and temperature from the ground to about 10000 ft, for one analysis hour.
(def file {:date "2020-03-01" :cycle-hour 12})
(def idx (index/fetch (s3/index-url-for file)))

(def wanted
  (index/select idx {:parameter #{"UGRD" "VGRD" "TMP"}
                     :level #(when-let [m (re-matches #"(\d+) mb" %)]
                               (>= (parse-long (second m)) 700))}))

(count wanted)                       ;; => 39 records
(/ (index/total-bytes wanted) 1e6)   ;; => 23.7 MB, out of a 400 MB file

;; Fetched concurrently and concatenated. A GRIB2 file is a concatenation of
;; self-describing messages, so the result is a valid GRIB2 file holding
;; exactly those records, readable by anything.
(def grib (fetch/concatenated (s3/url-for file) wanted {:user-agent "my-app/1.0"}))
```

## Retrieve, use, discard

The archive is permanent: files are present from 2014-08-01 through the current day, verified against the live bucket. So nothing needs keeping. Fetch what you need, extract your values, let the bytes go; peak storage is one record.

Measured: 39 records 12-way in about 3 seconds, which is 20 seconds a day at a 6-hourly cadence.

## API documentation

The full API reference is embedded in the JAR as Markdown via [codox-md](https://github.com/dcj/codox-md), and is discoverable at runtime through [clj-doc-browse](https://github.com/dcj/clj-doc-browse):

```clojure
(require '[doc.browse :as docs])

(docs/print-doc "hrrr.grid")
```

`hrrr.decode` is the one namespace absent from the embedded docs, and the reason is the opt-in dependency: doc generation loads every namespace to read its metadata, and that one cannot load without the `:grib` alias. Its docstrings are in the source and the usage is above.

## License

[MIT License](LICENSE) — Copyright (c) 2026 Clark Communications Corporation
