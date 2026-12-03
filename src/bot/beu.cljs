(ns bot.beu
  (:require
   ["fs/promises" :as fs]
   ["path" :as path]
   ["node-html-parser" :refer [parse]]
   [bot.http :as http]
   [bot.log :refer [log]]
   [bot.sha1 :as sha1]
   [clojure.string :as str]))

(def report-type-uri {"Untersuchungsbericht" "https://www.eisenbahn-unfalluntersuchung.de/SiteGlobals/Forms/Suche/Untersuchungsberichtesuche/Untersuchungsberichtesuche_Formular.html?sortOrder=dateOfIssue_dt+desc"
                      "Zwischenbericht" "https://www.eisenbahn-unfalluntersuchung.de/SiteGlobals/Forms/Suche/Untersuchungsberichtesuche/Zwischenberichtesuche_Formular.html?sortOrder=dateOfIssue_dt+desc"})

(def feed-uri "https://www.eisenbahn-unfalluntersuchung.de/BEU/DE/Service/RSS/_Functions/beu_rssnewsfeed.xml?nn=1686364")
(def discovery-cache-file "reports/beu-discovery.json")
(def check-interval-ms (* 6 60 60 1000))

(defn parse-feed [body]
  ;; node-html-parser hardcodes HTML <link> as self-closing even with custom
  ;; voidTag options. Rename RSS link elements before parsing to retain URLs.
  (parse (str/replace body #"(?i)<(/?)link(?=[\s>])" "<$1rss-link")))

(defn feed-fingerprint [{:keys [body]}]
  ;; The feed announces news, not report metadata. Hash the complete feed so
  ;; changed titles, links and descriptions all trigger rediscovery.
  (let [document (parse-feed body)]
    (when-not (and (.querySelector document "rss channel title")
                   (seq (.querySelectorAll document "rss channel item"))
                   (re-find #"</rss>\s*$" body))
      (throw (ex-info "Unexpected BEU RSS response (possibly a CAPTCHA); discovery cache was not updated" {})))
    (sha1/sha1-sum body)))

(defn uri [path]
  (str "https://www.eisenbahn-unfalluntersuchung.de"
       (when-not (str/starts-with? path "/") "/")
       (str/replace path #";jsessionid=[^?]*" "")))

(defn extract-uri [query fragment]
  (-> fragment
      (.querySelector query)
      (.getAttribute "href")
      uri))

(defn trim-text [value]
  (some-> value str/trim))

(defn extract-event-date [info]
  (or (->> info
           (re-find #"Ereignis vom:\s*([^,\n]+)")
           second
           trim-text)
      (throw (ex-info "Could not extract event date from BEU report details"
                      {:info info}))))

(defn add-report-id [report]
  (assoc report :report-id
         (str "[id:" (subs (->> (select-keys report [:report-type :report-date :event-location :event-type])
                                (sort-by (fn [[k _]] k)) pr-str sha1/sha1-sum) 0 10) "]")))

(defn overview-url [input]
  (let [url (js/URL. input)]
    (when-not (and (contains? #{"https:" "http:"} (.-protocol url))
                   (contains? #{"www.eisenbahn-unfalluntersuchung.de" "eisenbahn-unfalluntersuchung.de"}
                              (.-hostname url)))
      (throw (ex-info "--url must be a BEU report page or PDF URL" {})))
    (set! (.-pathname url) (str/replace (.-pathname url) #"(?i)\.pdf$" ".html"))
    (set! (.-search url) "")
    (set! (.-hash url) "")
    (.toString url)))

(defn extract-report-page [url {:keys [body]}]
  (let [document (parse body)
        main (.querySelector document "#main")
        info (some-> main (.querySelector ".info") .-text)
        title (some-> main (.querySelector "h1") .-text trim-text)
        download (some-> main (.querySelector "a.downloadLink") (.getAttribute "href"))
        report-type (cond (str/includes? url "/Zwischenberichte/") "Zwischenbericht"
                          (str/includes? url "/Untersuchungsberichte/") "Untersuchungsbericht")
        event-type (some->> info (re-find #"Thema:\s*(.+?),\s*Ereignis vom:") second trim-text)
        report-date (some->> info (re-find #"Publikation vom:\s*(\d{2}\.\d{2}\.\d{4})") second)]
    (when-not (and report-type info title download event-type report-date)
      (throw (ex-info "Could not read BEU report metadata; use its report detail page or PDF URL" {})))
    (add-report-id {:report-type report-type :report-date report-date
                    :event-type event-type :event-location title :event-date (extract-event-date info)
                    :report-overview-uri url
                    :report-pdf-uri (.toString (js/URL. (str/replace download "&amp;" "&") url))})))

(defn report-from-url+ [input]
  (let [url (overview-url input)]
    (-> (http/get+ url) (.then http/ensure-ok+) (.then #(extract-report-page url %)))))

(defn extract-search-results [report-type {:keys [body]}]
  (let [fragments (-> body
                      parse
                      (.querySelectorAll ".searchresult .row"))]
    (when (empty? fragments)
      (throw (ex-info "Unexpected empty BEU report list (possibly a CAPTCHA); discovery cache was not updated"
                      {:report-type report-type})))
    (->> fragments
         (map (fn [fragment]
                {:report-type (trim-text report-type)
                 :report-date (->> (-> fragment (.querySelector "p") .-text)
                                   (re-find #"Publikation vom: (.+)")
                                   last
                                   trim-text)
                 :report-overview-uri (->> fragment
                                           (extract-uri "a")
                                           trim-text)
                 :report-pdf-uri (->> fragment
                                      (extract-uri "a.downloadLink")
                                      trim-text)
                 :event-location (-> fragment
                                     (.querySelector "a")
                                     .-firstChild
                                     .-text
                                     trim-text)
                 :event-type (-> fragment
                                 (.querySelectorAll "p")
                                 last
                                 .-text
                                 trim-text)}))
         (map add-report-id))))

(defn has-report-details? [report]
  (contains? #{"Untersuchungsbericht" "Zwischenbericht"}
             (:report-type report)))

(defn fetch-one-report-detail+ [report]
  (-> (http/get+ (:report-overview-uri report))
      (.then http/ensure-ok+)
      (.then (fn [{:keys [body]}]
               (let [fragment (-> body
                                  parse
                                  (.querySelector "#main"))
                     info (some-> fragment
                                  (.querySelector ".info")
                                  .-text)
                     event-date (extract-event-date info)]
                 (assoc report :event-date event-date))))))

(defn fetch-reports-details+ [reports]
  (js/Promise.all
   (map (fn [report]
          (if (has-report-details? report)
            (fetch-one-report-detail+ report)
            report))
        reports)))

(defn fetch-reports+ [report-type]
  (-> (http/get+ (report-type-uri report-type))
      (.then http/ensure-ok+)
      (.then (partial extract-search-results report-type))))

(defn read-discovery-cache+ [path]
  (-> (fs/readFile path "utf8")
      (.then #(js->clj (.parse js/JSON %) :keywordize-keys true))
      (.catch (fn [error]
                (if (= "ENOENT" (.-code error)) nil (throw error))))))

(defn write-discovery-cache+ [path cache]
  (let [temporary (str path ".tmp")]
    (-> (fs/mkdir (path/dirname path) #js {:recursive true})
        (.then #(fs/writeFile temporary (.stringify js/JSON (clj->js cache))))
        (.then #(fs/rename temporary path)))))

(defn check-due? [cache now force?]
  (let [attempt (:last-attempt-at cache)]
    (or force? (not (number? attempt))
        ;; A clock adjustment must not postpone discovery indefinitely.
        (< now attempt) (>= (- now attempt) check-interval-ms))))

(defn cached-discovery? [cache fingerprint]
  (and (contains? #{1 2} (:version cache))
       (= fingerprint (:feed-fingerprint cache))
       (vector? (:reports cache)) (seq (:reports cache))))

(defn feed-entries [body]
  (mapv (fn [item]
          (reduce (fn [entry tag]
                    (if-let [element (.querySelector item (if (= tag "link") "rss-link" tag))]
                      (assoc entry (keyword tag) (str/trim (.-text element)))
                      entry))
                  {} ["title" "link" "description" "pubDate" "guid"]))
        (.querySelectorAll (parse-feed body) "rss channel item")))

(defn refresh-lists+ []
  ;; Don't start the second list after the first fails.
  (-> (fetch-reports+ "Untersuchungsbericht")
      (.then (fn [final-reports]
               (-> (fetch-reports+ "Zwischenbericht")
                   (.then #(vec (concat final-reports %))))))))

(defn check-feed+ [cache-file cache attempt now force?]
  (-> (http/get+ feed-uri)
      (.then http/ensure-ok+)
      (.then
       (fn [{:keys [body] :as response}]
         (let [fingerprint (feed-fingerprint response)
               changed? (not= fingerprint (:feed-fingerprint cache))
               entries (feed-entries body)
               updated (assoc attempt :feed-fingerprint fingerprint
                              :checked-at now :feed-entries entries
                              :feed-history (cond-> (vec (:feed-history cache))
                                              (or changed? (empty? (:feed-history cache)))
                                              (conj {:observed-at now :fingerprint fingerprint
                                                     :entries entries})))
               refresh? (or force? (not (cached-discovery? cache fingerprint)))]
           (if-not refresh?
             (do (log {:event "beu-discovery" :source "cache"})
                 (-> (write-discovery-cache+ cache-file updated)
                     (.then (constantly (:reports cache)))))
             (do
               (log {:event "beu-discovery" :source "html"
                     :reason (cond force? "forced"
                                   (nil? (:feed-fingerprint cache)) "first-run"
                                   changed? "feed-changed"
                                   :else "missing-reports")})
               (-> (refresh-lists+)
                   (.then (fn [reports]
                            (-> (write-discovery-cache+ cache-file
                                                        (assoc updated :reports reports :refreshed-at now))
                                (.then (constantly reports)))))))))))))

(defn discover-reports+
  ([] (discover-reports+ discovery-cache-file (.now js/Date)
                         (= "1" (.. js/process -env -BEU_FORCE_DISCOVERY))))
  ([cache-file now] (discover-reports+ cache-file now false))
  ([cache-file now force?]
   (-> (read-discovery-cache+ cache-file)
       (.then
        (fn [cache]
          (if-not (check-due? cache now force?)
            (do (log {:event "beu-discovery" :source "cooldown"
                      :next-check-at (+ (:last-attempt-at cache) check-interval-ms)})
                nil)
            (let [attempt (assoc cache :version 2 :last-attempt-at now)]
              ;; Persist before network access. Errors and CAPTCHAs also cool down,
              ;; while keeping the previous successful fingerprint and report list.
              (-> (write-discovery-cache+ cache-file attempt)
                  (.then #(check-feed+ cache-file cache attempt now force?))))))))))
