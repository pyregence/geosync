(ns geosync.rest-api-test
  (:require [clojure.string   :as s]
            [clojure.test     :refer [deftest is testing]]
            [geosync.rest-api :as rest]))

(def ^:private gridsubsets
  [{:gridSetName "EPSG:900913"
    :extent      {:coords [-1.3846911764546365E7 2903056.3663414554
                           -7855025.754906493 6284985.119406082]}}])

;; What GeoServer returns for a tile layer it created itself: full gridset
;; coverage, no extent.
(def ^:private gridsubsets-without-extent
  [{:gridSetName "EPSG:4326"}
   {:gridSetName "EPSG:900913"}])

(deftest update-cached-layer-metatiling-test
  (let [[method uri body content-type] (rest/update-cached-layer-metatiling
                                        "fire-detections_fire-history"
                                        "fire-history"
                                        1
                                        ["application/vnd.mapbox-vector-tile" "image/png" "image/jpeg"]
                                        gridsubsets)]
    (testing "PUTs to the layer's gwc endpoint"
      (is (= "PUT" method))
      (is (= "/../gwc/rest/layers/fire-detections_fire-history:fire-history.xml" uri))
      (is (= "application/xml" content-type)))

    (testing "asks for a 1x1 metatile, so one request renders one tile"
      (is (s/includes? body "<metaWidthHeight><int>1</int><int>1</int></metaWidthHeight>")))

    (testing "keeps the mime formats GeoServer already serves"
      (is (s/includes? body "<string>application/vnd.mapbox-vector-tile</string>"))
      (is (s/includes? body "<string>image/png</string>"))
      (is (s/includes? body "<string>image/jpeg</string>")))

    (testing "keeps the grid subsets it was handed"
      (is (s/includes? body "<gridSetName>EPSG:900913</gridSetName>"))
      (is (s/includes? body "<double>-7855025.754906493</double>")))

    (testing "sets no TIME filter: vector stores carry no time dimension"
      (is (not (s/includes? body "TIME"))))

    (testing "lets a request name its PSPS zonal column in env"
      (is (s/includes? body (str "<regexParameterFilter>"
                                 "<key>ENV</key>"
                                 "<defaultValue></defaultValue>"
                                 "<regex>^col:[a-z0-9]+_[a-z]+_[lah]$</regex>"
                                 "<normalize><locale></locale></normalize>"
                                 "</regexParameterFilter>"))))))

(deftest update-cached-layer-metatiling-honours-size-test
  (testing "the metatile size is the one passed in, not a constant"
    (let [[_ _ body] (rest/update-cached-layer-metatiling "ws" "l" 4 ["image/png"] gridsubsets)]
      (is (s/includes? body "<metaWidthHeight><int>4</int><int>4</int></metaWidthHeight>")))))

;; GWC throws ArrayIndexOutOfBoundsException hashing an empty <coords/> and the
;; PUT comes back 500.
(deftest update-cached-layer-metatiling-without-extent-test
  (let [[_ _ body] (rest/update-cached-layer-metatiling "ws" "l" 1 ["image/png"] gridsubsets-without-extent)]
    (testing "keeps every grid subset"
      (is (s/includes? body "<gridSetName>EPSG:4326</gridSetName>"))
      (is (s/includes? body "<gridSetName>EPSG:900913</gridSetName>")))
    (testing "writes no extent for a subset that has none"
      (is (not (s/includes? body "<extent>"))))))

(deftest update-cached-layer-without-extent-test
  (let [[_ _ body] (rest/update-cached-layer "ws" "l" #"^\d+$" gridsubsets-without-extent)]
    (testing "keeps every grid subset"
      (is (s/includes? body "<gridSetName>EPSG:4326</gridSetName>"))
      (is (s/includes? body "<gridSetName>EPSG:900913</gridSetName>")))
    (testing "writes no extent for a subset that has none"
      (is (not (s/includes? body "<extent>"))))))
