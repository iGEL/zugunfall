(ns bot.report-preview
  (:require ["fs/promises" :as fs]
            [bot.http :as http]
            [bot.pdf :as pdf]
            [clojure.string :as str]))

(defn json [value]
  (.stringify js/JSON (clj->js value) nil 2))

(defn write-json+ [path value]
  (fs/writeFile path (json value)))

(defn read-json-if-present+ [path]
  (-> (fs/readFile path "utf8")
      (.then #(js->clj (.parse js/JSON %) :keywordize-keys true))
      (.catch (fn [error]
                (if (= "ENOENT" (.-code error)) nil (throw error))))))

(defn pdf-buffer? [buffer]
  (= "%PDF-" (.toString (.subarray buffer 0 5) "ascii")))

(defn cached-pdf+ [uri path]
  (-> (fs/readFile path)
      (.catch (fn [error] (if (= "ENOENT" (.-code error)) nil (throw error))))
      (.then (fn [buffer]
               (when-not (and buffer (pdf-buffer? buffer))
                 (-> (http/raw-request+ uri {:method "GET"})
                     (.then (fn [response]
                              (when-not (.-ok response)
                                (throw (ex-info "Could not download report PDF" {:uri uri :status (.-status response)})))
                              (.arrayBuffer response)))
                     (.then (fn [data]
                              (let [buffer (js/Buffer.from data)]
                                (when-not (pdf-buffer? buffer)
                                  (throw (ex-info "BEU download is not a PDF" {:uri uri})))
                                (fs/writeFile (str path ".tmp") buffer))))
                     (.then #(fs/rename (str path ".tmp") path))))))))

(defn prepare-pdf+ [report directory]
  (-> (fs/mkdir directory #js {:recursive true})
      (.then (fn []
               (if (:pdf-path report)
                 (-> (fs/copyFile (:pdf-path report) (str directory "/report.pdf"))
                     (.then #(assoc report :pdf-path (str directory "/report.pdf"))))
                 (let [path (str directory "/report.pdf")]
                   (-> (cached-pdf+ (:report-pdf-uri report) path)
                       (.then #(assoc report :pdf-path path)))))))
      (.then pdf/add-page-count+)
      (.then pdf/add-text-content+)))

(defn selected-pages [report selections]
  ;; Only the visual description comes from the model; retain every character of extracted text.
  ;; Preserve its order, including any explicitly justified departure from PDF page order.
  (mapv (fn [selection]
          (let [page (nth (:pages report) (dec (:page selection)))
                description (if (string? (:image-description selection))
                              (str/trim (:image-description selection)) "")
                alt (if (str/blank? description)
                      (:text page)
                      (str "Bildbeschreibung:\n" description "\n\nText der Seite:\n" (:text page)
                           "\n\nDie Beschreibung des Bildes oder der Bilder wurde per KI generiert. Der Text wurde aus dem PDF extrahiert"))]
            (merge page (select-keys selection [:page :reason :roles :focus])
                   {:image-description description :alt alt})))
        selections))
