(ns bot.beu-access
  (:require ["fs/promises" :as fs]
            ["path" :as path]
            [bot.log :refer [log]]))

(def state-file "reports/beu-http-state.json")
(def spacing-ms (* 180 1000))
(def captcha-cooldown-ms (* 6 60 60 1000))
(defonce queue (atom (js/Promise.resolve nil)))

(defn now [] (.now js/Date))

(defn sleep+ [ms]
  (js/Promise. (fn [resolve] (js/setTimeout resolve ms))))

(defn read-state+ []
  (-> (fs/readFile state-file "utf8")
      (.then #(js->clj (.parse js/JSON %) :keywordize-keys true))
      (.catch (fn [error]
                (if (= "ENOENT" (.-code error)) {} (throw error))))))

(defn write-state+ [state]
  (-> (fs/mkdir (path/dirname state-file) #js {:recursive true})
      (.then #(fs/writeFile (str state-file ".tmp") (.stringify js/JSON (clj->js state))))
      (.then #(fs/rename (str state-file ".tmp") state-file))))

(defn request-turn+ [request]
  (-> (read-state+)
      (.then (fn [state]
               (when (> (or (:blocked-until state) 0) (now))
                 (throw (ex-info "BEU requests paused after a CAPTCHA; retry after the six-hour cooldown"
                                 {:type :beu-cooldown :blocked-until (:blocked-until state)})))
               (let [last-request (:last-request-at state)
                     wait-ms (if (and (number? last-request) (<= last-request (now)))
                               (max 0 (- (+ last-request spacing-ms) (now))) 0)]
                 (when (pos? wait-ms)
                   (log {:event "beu-request-wait" :wait-ms wait-ms}))
                 (-> (sleep+ wait-ms)
                     (.then #(write-state+ {:last-request-at (now)}))
                     (.then request)
                     (.catch (fn [error]
                               (if (= :beu-captcha (:type (ex-data error)))
                                 (-> (write-state+ {:last-request-at (now)
                                                    :blocked-until (+ (now) captcha-cooldown-ms)})
                                     (.then (fn [] (throw error))))
                                 (throw error))))))))))

(defn schedule+ [request]
  ;; Queue survives a failed request, but the persisted CAPTCHA block prevents
  ;; already queued callers from issuing more requests after detection.
  (let [result (.then @queue (fn [] (request-turn+ request)))]
    (reset! queue (.catch result (fn [_] nil)))
    result))
