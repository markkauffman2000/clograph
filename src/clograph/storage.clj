(ns clograph.storage
  (:require [clojure.edn :as edn]
            [clojure.pprint :as pprint])
  (:import [javafx.stage FileChooser FileChooser$ExtensionFilter]
           [java.io File]))

(defn choose-edn-file
  "Opens a native JavaFX file dialog for saving or opening .edn files."
  [mode]
  (let [fc (doto (FileChooser.)
             (.setTitle (if (= mode :save) "Save CloGraph as EDN" "Open CloGraph EDN File"))
             (.setInitialDirectory (File. (System/getProperty "user.dir"))))]
    (.addAll (.getExtensionFilters fc)
             [(FileChooser$ExtensionFilter. "EDN files (*.edn)" ["*.edn"])
              (FileChooser$ExtensionFilter. "All files (*.*)" ["*.*"])])
    (if (= mode :save)
      (.showSaveDialog fc nil)
      (.showOpenDialog fc nil))))

(defn sanitize-graph
  "Strips transient UI flags and execution caches so only graph structure is saved."
  [graph]
  {:nodes (mapv (fn [n]
                  (-> n
                      (dissoc :editing? :op-text)
                      (assoc :result nil)))
                (:nodes graph))
   :edges (:edges graph)})

(defn save-graph!
  "Persists graph data as pretty-printed EDN to a File. Ensures .edn extension."
  [^File file graph]
  (let [path (.getAbsolutePath file)
        target-path (if (.endsWith path ".edn") path (str path ".edn"))
        target-file (File. target-path)
        data (sanitize-graph graph)]
    (spit target-file (with-out-str (pprint/pprint data)))
    target-file))

(defn load-graph
  "Reads and parses an EDN file. Throws ex-info if schema is invalid."
  [^File file]
  (let [raw (slurp file)
        data (edn/read-string raw)]
    (if (and (vector? (:nodes data)) (vector? (:edges data)))
      data
      (throw (ex-info "Invalid CloGraph format: expected {:nodes [...] :edges [...]}"
                      {:data data})))))