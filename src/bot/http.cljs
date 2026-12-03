(ns bot.http
  (:require
   ["node-fetch" :as node-fetch]
   ["node-fetch$default" :as fetch]
   [bot.beu-access :as beu-access]
   [clojure.string :as string]))

(def default-user-agent "zugunfall/0.0.1 (+https://github.com/iGEL/zugunfall)")

(defn request-options [opts]
  (let [options (clj->js opts)
        headers (node-fetch/Headers. (.-headers options))
        configured (some-> (.. js/process -env -HTTP_USER_AGENT) string/trim)]
    (when-not (.has headers "user-agent")
      (.set headers "user-agent" (if (string/blank? configured) default-user-agent configured)))
    (aset options "headers" headers)
    options))

(defn ensure-ok+ [{:keys [ok? status uri] :as response}]
  (js/Promise. (fn [resolve reject]
                 (if ok?
                   (resolve response)
                   (reject (ex-info (str "Request to " uri " failed, expected 200-299 response, but got " status "\n" (pr-str response))
                                    response))))))

(defn parse-json+ [{:keys [body]
                    {:keys [content-type]} :headers
                    :as response}]
  (if (-> content-type first string/lower-case (string/starts-with? "application/json"))
    (let [json (.parse js/JSON body)]
      (assoc response :body (js->clj json :keywordize-keys true)))
    response))

(defn beu-uri? [uri]
  (boolean (and (string? uri)
                (re-find #"(?i)^https?://(?:www\.)?eisenbahn-unfalluntersuchung\.de(?:[/:?#]|$)" uri))))

(defn ensure-no-beu-captcha [{:keys [uri final-uri status headers body] :as response}]
  (when (beu-uri? uri)
    (let [evidence (cond
                     (re-find #"(?i)/fortiadc_captcha(?:/|[?#]|$)" (or final-uri "")) "redirect-url"
                     (re-find #"(?i)/fortiadc_captcha(?:/|[?#]|$)" (or (first (:location headers)) "")) "location-header"
                     (and (string? body)
                          (re-find #"(?i)fortiadc_captcha" body)) "fortiadc-html")]
      (when evidence
        ;; Do not log the response body, cookies or challenge answers.
        (throw (ex-info (str "BEU CAPTCHA detected (FortiADC, " evidence ") for " uri
                             "; HTTP " status "; final URL " final-uri)
                        {:type :beu-captcha :uri uri :final-uri final-uri
                         :status status :evidence evidence})))))
  response)

(defn check-beu-response+ [uri response]
  (let [metadata {:uri uri :final-uri (.-url response)
                  :status (.-status response)
                  :headers (js->clj (.raw (.-headers response)) :keywordize-keys true)}]
    (try
      (ensure-no-beu-captcha metadata)
      (catch :default error
        (when-let [stream (.-body response)] (.destroy ^js stream))
        (throw error)))
    ;; A challenge may also be served directly at the original URL.
    ;; Buffer HTML and recreate its response for callers. Reading a clone alone
    ;; can stall on node-fetch's stream backpressure for large pages.
    (if (and (beu-uri? uri)
             (re-find #"(?i)text/html|application/xhtml\+xml"
                      (or (.get (.-headers response) "content-type") "")))
      (-> (.text response)
          (.then (fn [body]
                   (ensure-no-beu-captcha (assoc metadata :body body))
                   (node-fetch/Response.
                    body #js {:url (.-url response)
                              :status (.-status response)
                              :statusText (.-statusText response)
                              :headers (.-headers response)
                              :counter (if (.-redirected response) 1 0)}))))
      response)))

(defn raw-request+
  ([uri]
   (raw-request+ uri {}))
  ([uri opts]
   (let [request #(-> (fetch uri (request-options opts))
                      (.then (partial check-beu-response+ uri)))]
     (if (beu-uri? uri)
       (beu-access/schedule+ request)
       (request)))))

(defn request+ [uri opts]
  (-> (raw-request+ uri (clj->js opts))
      (.then (fn [response]
               (-> (js/Promise.all [{:uri uri
                                     :final-uri (.-url response)
                                     :redirected? (.-redirected response)
                                     :status (.-status response)
                                     :ok? (.-ok response)
                                     :headers (-> response
                                                  .-headers
                                                  .raw
                                                  (js->clj :keywordize-keys true))}
                                    (.text response)])
                   (.then (fn [[response-map body]]
                            (assoc response-map :body body))))))))

(defn get+
  ([uri]
   (get+ uri {}))
  ([uri opts]
   (request+ uri (assoc opts :method "GET"))))

(defn post+
  ([uri body]
   (post+ uri body {}))
  ([uri body opts]
   (request+ uri (assoc opts
                        :method "POST"
                        :body body))))

(defn post-json+
  ([uri body]
   (post-json+ uri body {}))
  ([uri body opts]
   (post+ uri
          (.stringify js/JSON (clj->js body))
          (assoc-in opts [:headers :content-type] "application/json"))))

(defn multi-part-post+
  ([uri parts]
   (multi-part-post+ uri parts {}))
  ([uri parts opts]
   (let [form-data (node-fetch/FormData.)]
     (doseq [{:keys [name file value content-type]} parts]
       (if file
         (.set form-data name (node-fetch/fileFromSync file content-type))
         (.set form-data name value)))
     (post+ uri form-data opts))))
