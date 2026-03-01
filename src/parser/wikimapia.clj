(ns parser.wikimapia
  (:require
    [clj-http.client :as http]
    [cheshire.core :as cheshire]
    [clojure.java.io :as io]
    [clojure.string :as s]))

;; =============================================================================
;; Wikimapia parser (standalone)
;;
;; Цель: работать независимо от odysseus/tabtree, чтобы спокойно запускаться в
;; Windows через `lein repl`.
;;
;; REPL:
;;   (require 'parser.wikimapia)
;;   (parser.wikimapia/id->edn 40537117)
;;   (parser.wikimapia/ids->edn [40537117 10577307])
;;   (parser.wikimapia/build-houses-wikimapia!)
;;
;; ENV:
;;   WIKIMAPIA_API_KEY  - ключ Wikimapia API (обязательно)
;;   TAGANROG_KB_ROOT   - корень репозитория/БЗ (опционально)
;; =============================================================================

(defn- env ^String [k]
  (System/getenv k))

(def KB-ROOT
  (or (env "TAGANROG_KB_ROOT")
      ;; дефолт под Windows (под Linux просто выставь TAGANROG_KB_ROOT)
      "C:/taganrog-history-kb-main"))

(def WIKIMAPIA_API_KEY (env "WIKIMAPIA_API_KEY"))

;; --- runtime toggles ---
(defn- truthy-env? [^String v]
  (contains? #{"1" "true" "TRUE" "yes" "YES" "on" "ON"} (or v "")))

(def WM-VERBOSE? (truthy-env? (env "WIKIMAPIA_VERBOSE")))
(def WM-PRINT-BODY? (truthy-env? (env "WIKIMAPIA_PRINT_BODY")))
(def WM-NO-CACHE? (truthy-env? (env "WIKIMAPIA_NO_CACHE")))

(def WIKIMAPIA-HTTP-LOG
  (str KB-ROOT "/_generated/wikimapia_http.log"))

(def ^:dynamic *wm-verbose*
  "Можно включать точечно: (binding [parser.wikimapia/*wm-verbose* true] ...)"
  false)

(defn- now-str []
  (str (java.time.LocalDateTime/now)))

(defn- snippet [s n]
  (cond
    (nil? s) nil
    (<= (count s) n) s
    :else (str (subs s 0 n) "…")))

(defn- vlog [& xs]
  (when (or WM-VERBOSE? *wm-verbose*)
    (binding [*out* *err*]
      (apply println xs))))



;; --- пути ---
(def HOUSES-INDEXES-TREE
  (str KB-ROOT "/facts/houses/indexes.tree"))

(def HOUSES-WIKIMAPIA-TREE
  (str KB-ROOT "/facts/houses/houses_wikimapia.tree"))

(def WIKIMAPIA-FULL-DUMP-EDN
  (str KB-ROOT "/_generated/wikimapia_houses_full.edn"))

(def WIKIMAPIA-ERRORS-EDN
  (str KB-ROOT "/_generated/wikimapia_errors.edn"))

(def PHOTO-REPOSITORY
  (str KB-ROOT "/photo/wikimapia/"))

;; Новый кэш: по одному файлу на WMID (быстро для тысяч объектов)
(def CACHE-DIR
  (str KB-ROOT "/cache/wikimapia/"))

;; Легаси-кэш (если у тебя был старый вариант): огромная EDN-map в одном файле
(def LEGACY-RESPONSE-CACHE
  (str KB-ROOT "/cache/wm-response-cache.edn"))

;; =============================================================================
;; IO helpers
;; =============================================================================

(defn- ensure-parent-dirs! [filepath]
  (let [f (io/file filepath)
        parent (.getParentFile f)]
    (when parent (.mkdirs parent)))
  filepath)

(defn- file-exists? [path]
  (and path (.exists (io/file path))))

(defn- slurp-utf8 [path]
  (slurp path :encoding "UTF-8"))

(defn- spit-utf8! [path s]
  (ensure-parent-dirs! path)
  (spit path s :encoding "UTF-8")
  true)

(defn- append-utf8! [path s]
  (ensure-parent-dirs! path)
  (with-open [w (io/writer path :encoding "UTF-8" :append true)]
    (.write w (str s "\n")))
  true)

(defn- safe-read-edn-file [filepath]
  (try
    (let [f (io/file filepath)]
      (cond
        (not (.exists f)) nil
        (= 0 (.length f)) nil
        :else (read-string (slurp-utf8 filepath))))
    (catch Exception _ nil)))

(defn- sanitize-cell [x]
  (-> (str (or x ""))
      (s/replace #"\t" " ")
      (s/replace #"\r?\n" " ")))

;; =============================================================================
;; Cache (file-per-id + legacy migration)
;; =============================================================================

(defn- normalize-id [id]
  (cond
    (nil? id) nil
    (string? id) (s/trim id)
    :else (str id)))

(defn- cache-filepath [id]
  (str CACHE-DIR (normalize-id id) ".json"))

(defn- cache-get-file [id]
  (let [p (cache-filepath id)]
    (when (file-exists? p)
      (slurp-utf8 p))))

(defn- cache-put-file! [id body]
  (let [p (cache-filepath id)]
    (ensure-parent-dirs! p)
    (spit-utf8! p body)
    body))

(def ^:private legacy-cache*
  (delay (safe-read-edn-file LEGACY-RESPONSE-CACHE)))

(def ^:private bad-legacy-ids*
  "Если легаси-кэш содержит «ядовитые» ответы (throttle/debug/html), мы запоминаем id и игнорим их."
  (atom #{}))

(defn- legacy-cache-get [id]
  (let [id (normalize-id id)]
    (when-not (contains? @bad-legacy-ids* id)
      (when-let [m @legacy-cache*]
        (get m id)))))

(defn- cache-get [id]
  (or (cache-get-file id)
      (legacy-cache-get id)))

(defn- cache-put! [id body]
  (cache-put-file! id body))

;; =============================================================================
;; HTTP
;; =============================================================================


(defn- require-api-key! []
  (when-not (seq WIKIMAPIA_API_KEY)
    (throw (ex-info "ENV WIKIMAPIA_API_KEY is not set" {}))))

(defn- log-http! [m]
  (try
    (append-utf8! WIKIMAPIA-HTTP-LOG (pr-str (assoc m :ts (now-str))))
    (catch Exception _ nil)))

(defn- cache-delete! [id]
  (let [p (cache-filepath id)]
    (try
      (when (file-exists? p)
        (.delete (io/file p)))
      (catch Exception _ nil))
    true))

(defn- fetch-wikimapia-response [id]
  (require-api-key!)
  (let [id (normalize-id id)
        url (format
              (str "http://api.wikimapia.org/?function=place.getbyid"
                   "&key=%s&id=%s&language=ru&format=json")
              WIKIMAPIA_API_KEY id)
        started (System/currentTimeMillis)
        opts {:as :text
              :socket-timeout 20000
              :conn-timeout 20000
              ;; важно: хотим ВИДЕТЬ тело ответа даже при 4xx/5xx
              :throw-exceptions false
              ;; чтобы JVM-прокси (socksProxyHost, https.proxyHost и т.п.) точно учитывались
              :use-system-properties true}]
    (try
      (let [resp (http/get url opts)
            took (- (System/currentTimeMillis) started)]
        (assoc resp :url url :took-ms took))
      (catch Throwable t
        {:url url
         :took-ms (- (System/currentTimeMillis) started)
         :exception (str (class t))
         :error (or (.getMessage t) (str t))}))))

(defn- safe-parse-json [s]
  (try
    (cheshire/parse-string s)
    (catch Exception _ nil)))

(defn- fruitful-json? [j]
  (boolean (or (get-in j ["location" "lat"])
               (get-in j ["location" "lon"]))))

(defn- rate-limit-debug? [debug status]
  (let [code (get debug "code")
        msg  (s/lower-case (str (get debug "message")))]
    (or (= 429 status)
        (= 1004 code)
        (s/includes? msg "key limit")
        (s/includes? msg "limit has been reached")
        (s/includes? msg "too many requests")
        (s/includes? msg "rate limit")
        (s/includes? msg "throttl"))))

(defn- classify-wikimapia-response
  "Добавляет к resp:
   :kind   one of #{:ok :rate-limit :debug :wm-error :http-error :no-location :non-json :exception :empty}
   :json   распарсенный JSON (если удалось)
   :debug  json[\"debug\"] (если есть)
   :wm-error json[\"error\"] (если есть)
   :snippet 800 символов тела (для логов/консоли)"
  [{:keys [status body error exception] :as resp}]
  (let [json (when (string? body) (safe-parse-json body))
        debug (when (map? json) (get json "debug"))
        wm-err (when (map? json) (get json "error"))
        kind (cond
               exception :exception
               (nil? body) :empty
               (nil? json) :non-json
               debug (if (rate-limit-debug? debug status) :rate-limit :debug)
               (some? wm-err) :wm-error
               (and (number? status) (>= status 400)) :http-error
               (not (fruitful-json? json)) :no-location
               :else :ok)]
    (assoc resp
           :kind kind
           :json json
           :debug debug
           :wm-error wm-err
           :snippet (snippet body 800))))

(defn- cacheable-response? [classified]
  (= :ok (:kind classified)))

(defn- get-wikimapia-classified
  "Возвращает классифицированный ответ (см. classify-wikimapia-response).
   Не кэширует «ядовитые» ответы (debug/limit/html/4xx).
   Если в кэше лежит «яд» — удаляем его, чтобы не ловить вечную блокировку."
  ([id] (get-wikimapia-classified id {}))
  ([id {:keys [use-cache?] :or {use-cache? (not WM-NO-CACHE?)}}]
   (let [id (normalize-id id)]
     (when use-cache?
       (when-let [cached (cache-get id)]
         (let [c (classify-wikimapia-response {:status 200 :body cached :url :cache :from :cache})]
           (if (cacheable-response? c)
             ;; легаси-ответы можно мигрировать в новый файл-кэш, но только если они нормальные
             (do
               (when (and (not (file-exists? (cache-filepath id)))
                          (legacy-cache-get id))
                 (cache-put! id cached))
               c)
             (do
               (vlog "WM cache poisoned -> drop" id "kind" (:kind c) "snippet:" (:snippet c))
               ;; удаляем файл-кэш; легаси-ключ помечаем как плохой
               (cache-delete! id)
               (swap! bad-legacy-ids* conj id))))))

     (let [resp (fetch-wikimapia-response id)
           c (-> resp
                 (assoc :from :net)
                 classify-wikimapia-response)]
       (when-not (cacheable-response? c)
         (log-http! {:wm-id id
                     :url (:url c)
                     :status (:status c)
                     :kind (:kind c)
                     :took-ms (:took-ms c)
                     :debug (:debug c)
                     :wm-error (:wm-error c)
                     :snippet (:snippet c)
                     ;; полное тело — только если явно включили (иначе файл раздуется)
                     :body (when WM-PRINT-BODY? (:body c))}))
       (when (cacheable-response? c)
         (cache-put! id (:body c)))
       c))))

(defn- maybe-throw-for-retry
  "Для with-retries: на таймаутах/5xx можно попробовать повторить.
   На rate-limit/debug/error — НЕ ретраим, чтобы не добивать API."
  [classified]
  (let [{:keys [kind status]} classified]
    (when (or (= kind :exception)
              (and (= kind :http-error) (number? status) (>= status 500)))
      (throw (ex-info "wikimapia transient error" classified)))
    classified))

(defn- with-retries
  "Вызов thunk с ретраями (для сетевых/5xx ошибок)."
  [thunk {:keys [retries backoff-ms max-backoff-ms]
          :or   {retries 3 backoff-ms 500 max-backoff-ms 8000}}]
  (loop [attempt 0
         backoff backoff-ms]
    (let [res (try
                {:ok true :val (thunk)}
                (catch Exception e
                  {:ok false :ex e}))]
      (if (:ok res)
        (:val res)
        (if (< attempt retries)
          (do
            (Thread/sleep backoff)
            (recur (inc attempt) (min (* 2 backoff) max-backoff-ms)))
          (throw (:ex res)))))))

;; =============================================================================
;; JSON -> EDN
;; =============================================================================

(defn- polygon-sequence
  "[{x 38.9 y 47.2} ...] -> [x1 y1 x2 y2 ...]"
  [polygon]
  (when (seq polygon)
    (vec (mapcat (fn [c] [(c "x") (c "y")]) polygon))))

(defn- polygon->csv
  "[x1 y1 x2 y2 ...] -> \"x1,y1,x2,y2,...\""
  [poly]
  (when (seq poly)
    (->> poly (map str) (s/join ","))))

(defn- get-urls-from-description [description]
  (when (seq description)
    (->> (re-seq #"https?://[^\s\)\]\}\>,\"]+" description)
         distinct
         vec)))

(defn- get-photos [json]
  (when-let [photos (get json "photos")]
    (->> photos
         (map #(or (get % "big_url") (get % "url")))
         (remove nil?)
         vec)))

(defn- categories->titles [json]
  (let [cats (get json "categories")]
    (->> cats
         (map #(get % "title"))
         (remove nil?)
         vec)))

(defn- any-in
  "Пробует несколько путей (в JSON-map) и возвращает первое не-nil."
  [m paths]
  (some (fn [p] (get-in m p)) paths))


(defn id->edn
  "Fetches Wikimapia place by id and returns normalized EDN map.

   Важно: ключи в выдаче — такие же, как в старых fact-деревьях
   (wm-название, wm-строка-улицы, wm-номер-дома, wm-редактор, bounds и т.д.).

   Чтобы видеть детали в консоли:
     set WIKIMAPIA_VERBOSE=1
     set WIKIMAPIA_PRINT_BODY=1   ;; опционально (будет печатать тело целиком в лог-файл для ошибок)
     set WIKIMAPIA_NO_CACHE=1     ;; игнорировать кэш
  "
  [id]
  (let [id (normalize-id id)
        resp (with-retries #(-> (get-wikimapia-classified id {})
                                maybe-throw-for-retry) {})
        {:keys [kind json status url took-ms debug wm-error error exception snippet from]} resp
        id-long (some-> id Long/parseLong)]
    (when (not= kind :ok)
      (binding [*out* *err*]
        (println (format "WIKIMAPIA[%s] kind=%s status=%s took=%sms" id kind (or status "-") (or took-ms "-")))
        (when debug (println "  debug:" debug))
        (when wm-error (println "  error:" wm-error))
        (when (and (or error exception) (not debug) (not wm-error))
          (println "  exception:" (or error exception)))
        (println "  url:" url)
        (println "  snippet:" (or snippet "<no body>"))))

    (cond
      (not= kind :ok)
      {:wm-id id-long
       :wm-url (or (when (string? url) url) (str "http://wikimapia.org/" id "/ru/"))
       :from from
       :http-status status
       :error-kind kind
       :fatal? (= kind :rate-limit)
       :wm-debug debug
       :wm-error wm-error
       :wm-snippet snippet
       :error (case kind
                :rate-limit (str "Wikimapia throttling/rate-limit: " (or (get debug "message") "unknown"))
                :debug (str "Wikimapia debug: " (or (get debug "message") debug))
                :wm-error (str "Wikimapia error: " wm-error)
                :http-error (str "HTTP error from Wikimapia: " status)
                :non-json (str "Non-JSON response from API" (when status (str " (HTTP " status ")")))
                :exception (str "Exception while calling Wikimapia: " (or error exception))
                :no-location (str "No location in response: " (or wm-error (get json "error") debug "unknown"))
                :empty "Empty response from API"
                (str "Wikimapia error (" kind ")"))}

      :else
      (let [loc (get json "location")
            poly (polygon-sequence (get json "polygon"))
            urls (get-urls-from-description (get json "description"))
            photos (get-photos json)
            cats (categories->titles json)
            ;; возможные варианты полей в API (на всякий случай)
            street (or (get json "street")
                       (any-in json [["address" "street"] ["location" "street"] ["location" "street_name"]]))
            house  (or (get json "house")
                       (any-in json [["address" "house"] ["location" "house"] ["location" "house_number"]]))
            editor (or (get json "editor")
                       (any-in json [["edit_info" "user"] ["edit_info" "username"]
                                     ["editInfo" "user"] ["editInfo" "username"]
                                     ["created_by" "user"] ["created_by" "username"]]))
            comments (or (get json "comments")
                         (get json "comments_count")
                         (get json "comment_count")
                         (any-in json [["comments" "count"]]))
            wm-url (or (get json "url")
                       (str "http://wikimapia.org/" id "/ru/"))]
        (cond->
          {:wm-id id-long
           :wm-url wm-url
           :url urls
           :wm-название (get json "title")
           :описание (get json "description")
           :wm-категория cats
           :lat (or (get-in json ["location" "lat"]) (get loc "lat"))
           :lon (or (get-in json ["location" "lon"]) (get loc "lon"))
           :north (or (get-in json ["location" "north"]) (get loc "north"))
           :south (or (get-in json ["location" "south"]) (get loc "south"))
           :west  (or (get-in json ["location" "west"])  (get loc "west"))
           :east  (or (get-in json ["location" "east"])  (get loc "east"))
           :wm-число-комментариев comments
           :wm-редактор editor
           :фото photos
           :polygon poly}

          (seq street) (assoc :wm-строка-улицы street)
          (seq house)  (assoc :wm-номер-дома house))))))

;; =============================================================================
;; indexes.tree -> список {house-id wmid}
;; =============================================================================

(defn read-houses-indexes
  "Читает facts/houses/indexes.tree и возвращает вектор элементов:
   {:house-id \"Некрасовский_51\" :wm-id 40537117}

   indexes.tree — это tabtree-стиль, но нам достаточно регулярки, без библиотек."
  ([] (read-houses-indexes HOUSES-INDEXES-TREE))
  ([filepath]
   (with-open [r (io/reader filepath :encoding "UTF-8")]
     (->> (line-seq r)
          (filter #(s/starts-with? % "\t"))
          (keep (fn [line]
                  (let [t (s/trim line)]
                    (when-let [[_ hid wmid] (re-matches #"^([^\s]+).*\bwm:(\d+)\b.*$" t)]
                      {:house-id hid
                       :wm-id (Long/parseLong wmid)}))))
          vec))))

(defn- existing-house-ids
  "Для режима resume: вытаскивает ключи уже записанных домов из houses_wikimapia.tree."
  [out-file]
  (if (file-exists? out-file)
    (with-open [r (io/reader out-file :encoding "UTF-8")]
      (->> (line-seq r)
           (filter #(s/starts-with? % "\t"))
           (keep (fn [line]
                   (second (re-find #"^\t([^\s]+)" line))))
           set))
    #{}))

;; =============================================================================
;; EDN map -> tabtree line
;; =============================================================================

(def ^:private preferred-order
  [;; примерно как в старых деревьях
   :wm-название
   :wm-строка-улицы
   :wm-номер-дома
   :lat :lon
   :north :west :east :south
   :wm-число-комментариев
   :wm-редактор
   :wm-категория
   :wm-url
   :url
   :фото
   :описание
   :polygon
   :wm-id])

(defn- escape-tabtree-str [^String s]
  (-> (sanitize-cell s)
      (s/replace "\\" "\\\\")
      (s/replace "\"" "\\\"") ))

(defn- fmt-scalar [v]
  (cond
    (nil? v) nil
    (string? v) (str "\"" (escape-tabtree-str v) "\"")
    (number? v) (str v)
    ;; иногда в окружениях/шадоуинге `boolean?` может не резолвиться,
    ;; поэтому проверяем напрямую JVM-тип.
    (instance? Boolean v) (if v "true" "false")
    ;; keyword/symbol/прочее — в строку
    :else (str "\"" (escape-tabtree-str (str v)) "\"")))

(defn- fmt-value [v]
  (cond
    (nil? v) nil
    ;; polygon — лучше как csv без пробелов (как в quarters_wikimapia.tree)
    (and (sequential? v) (every? number? v))
    (s/join "," (map str v))

    (sequential? v)
    (let [xs (->> v (remove nil?) (map fmt-scalar) (remove nil?) vec)]
      (when (seq xs) (s/join "," xs)))

    :else (fmt-scalar v)))

(defn- ordered-keys [m]
  (let [ks (set (keys m))
        rest-ks (sort (remove (set preferred-order) (keys m)))]
    (concat (filter ks preferred-order) rest-ks)))

(defn- map->tabtree-line
  [house-id m]
  (let [m (dissoc m :error)
        ;; url иногда в виде вектора — в старых деревьях это тоже ок
        tokens (->> (ordered-keys m)
                    (keep (fn [k]
                            (let [v (get m k)
                                  fv (fmt-value v)]
                              (when (seq (str fv))
                                (str (name k) ":" fv)))))
                    vec)]
    (str "\t" house-id
         (when (seq tokens)
           (str " " (s/join " " tokens))))))

(defn- ensure-tabtree-header!
  "Создаёт файл и пишет header, если файл ещё не существует/пустой."
  [out-file header-line]
  (let [f (io/file out-file)]
    (when (or (not (.exists f)) (= 0 (.length f)))
      (spit-utf8! out-file (str header-line "\n")))))

;; =============================================================================
;; Потоковый парсинг домов из indexes.tree -> houses_wikimapia.tree
;; =============================================================================

(defn build-houses-wikimapia!
  "Главная функция для поточного парсинга.

  По умолчанию:
    - берёт house-id и wm-id из facts/houses/indexes.tree
    - подтягивает данные из Wikimapia
    - дописывает факты в facts/houses/houses_wikimapia.tree

  Опции:
    :indexes-file   путь к indexes.tree
    :out-file       куда писать tabtree (по умолчанию facts/houses/houses_wikimapia.tree)
    :header-line    первая строка tabtree (по умолчанию 'processed_houses +a:Здание')
    :resume?        true => пропускать уже записанные house-id
    :throttle-ms    пауза между запросами (по умолчанию 200)
    :limit          ограничить кол-во объектов (для теста)
    :dump-full-edn? писать полный EDN-дамп построчно в _generated/wikimapia_houses_full.edn
    :flush-every    flush writer каждые N строк (по умолчанию 50)

  Возвращает summary-map.
  "
  ([] (build-houses-wikimapia! {}))
  ([{:keys [indexes-file out-file header-line resume? throttle-ms limit
            dump-full-edn? flush-every progress-every abort-on-rate-limit?]
     :or   {indexes-file HOUSES-INDEXES-TREE
            out-file HOUSES-WIKIMAPIA-TREE
            header-line "processed_houses +a:Здание"
            resume? true
            throttle-ms 200
            dump-full-edn? true
            flush-every 50
            progress-every 50
            abort-on-rate-limit? true}}]
   (let [pairs (read-houses-indexes indexes-file)
         pairs (if (number? limit) (subvec pairs 0 (min (count pairs) (int limit))) pairs)
         already (when resume? (existing-house-ids out-file))
         total (count pairs)]

     (ensure-tabtree-header! out-file header-line)
     (ensure-parent-dirs! WIKIMAPIA-ERRORS-EDN)
     (ensure-parent-dirs! WIKIMAPIA-FULL-DUMP-EDN)

     (with-open [w (io/writer out-file :encoding "UTF-8" :append true)]
       (loop [xs pairs
              i 0
              done 0
              skipped 0
              errors 0]
         (if (empty? xs)
           {:total total
            :done done
            :skipped skipped
            :errors errors
            :out-file out-file}
           (let [{:keys [house-id wm-id]} (first xs)]
             (cond
               (and resume? (contains? already house-id))
               (recur (rest xs) (inc i) done (inc skipped) errors)

               :else
               
(let [m (try
          (id->edn wm-id)
          (catch Exception e
            {:wm-id wm-id
             :error-kind :exception
             :error (.getMessage e)}))]
  (cond
    (and abort-on-rate-limit? (:fatal? m))
    (do
      (append-utf8! WIKIMAPIA-ERRORS-EDN (pr-str (assoc m :house-id house-id)))
      (binding [*out* *err*]
        (println (format "ABORT: Wikimapia rate-limit/throttle. house=%s wm-id=%s. Details: %s"
                         house-id wm-id WIKIMAPIA-HTTP-LOG)))
      {:total total
       :done done
       :skipped skipped
       :errors (inc errors)
       :aborted? true
       :reason :rate-limit
       :out-file out-file})

    (:error m)
    (do
      (append-utf8! WIKIMAPIA-ERRORS-EDN (pr-str (assoc m :house-id house-id)))
      (let [errors (inc errors)
            i2 (inc i)]
        (when (and progress-every (pos? (int progress-every)) (zero? (mod i2 (int progress-every))))
          (binding [*out* *err*]
            (println (format "PROGRESS %d/%d  ok=%d  err=%d  skipped=%d"
                             i2 total done errors skipped))))
        (when (pos? throttle-ms) (Thread/sleep throttle-ms))
        (recur (rest xs) i2 done skipped errors)))

    :else
    (let [line (map->tabtree-line house-id (assoc m :wm-id wm-id))
          done2 (inc done)
          i2 (inc i)]
      (.write w (str line "\n"))
      (when dump-full-edn?
        (append-utf8! WIKIMAPIA-FULL-DUMP-EDN (pr-str (assoc m :house-id house-id))))
      (when (and flush-every (pos? flush-every) (zero? (mod done2 flush-every)))
        (.flush w))
      (when (and progress-every (pos? (int progress-every)) (zero? (mod i2 (int progress-every))))
        (println (format "PROGRESS %d/%d  ok=%d  err=%d  skipped=%d"
                         i2 total done2 errors skipped)))
      (when (pos? throttle-ms) (Thread/sleep throttle-ms))
      (recur (rest xs) i2 done2 skipped errors))))
)))))))
)

;; =============================================================================
;; Утилиты: батч по списку WMID (когда ты даёшь массив id)
;; =============================================================================

(defn ids->edn
  "(ids->edn [1 2 3]) -> vector of maps. Для тысяч лучше использовать build-houses-wikimapia!"
  ([ids] (ids->edn ids {}))
  ([ids {:keys [throttle-ms] :or {throttle-ms 0}}]
   (mapv (fn [id]
           (let [m (try (id->edn id)
                        (catch Exception e {:wm-id id :error (.getMessage e)}))]
             (when (pos? throttle-ms) (Thread/sleep throttle-ms))
             m))
         ids)))

(defn stream-ids->edn-lines!
  "Пишет построчный EDN (по одной map на строку) для набора WMID.
   Удобно как промежуточный дамп."
  ([ids out-file] (stream-ids->edn-lines! ids out-file {}))
  ([ids out-file {:keys [throttle-ms] :or {throttle-ms 200}}]
   (ensure-parent-dirs! out-file)
   (doseq [id ids]
     (let [m (try (id->edn id)
                  (catch Exception e {:wm-id id :error (.getMessage e)}))]
       (append-utf8! out-file (pr-str m))
       (when (pos? throttle-ms) (Thread/sleep throttle-ms))))
   out-file))

(defn download-photos!
  "Скачивает фото для домов из facts/houses/houses_wikimapia.tree.

  Важно: парсит только ключ 'фото:' в строках; без tabtree-lib.
  Структура:
    photo/wikimapia/<wmid>/<filename>"
  ([] (download-photos! {}))
  ([{:keys [tree-file] :or {tree-file HOUSES-WIKIMAPIA-TREE}}]
   (let [re-photo #"\\bфото:([^\\s]+)"
         re-wmid  #"\\bwm-id:(\\d+)"
         parse-photos (fn [line]
                        (when-let [[_ blob] (re-find re-photo line)]
                          ;; blob = "url1","url2" ...
                          (->> (s/split blob #",(?=\")")
                               (map #(s/replace % #"^\"|\"$" ""))
                               (remove s/blank?)
                               vec)))]
     (with-open [r (io/reader tree-file :encoding "UTF-8")]
       (doseq [line (line-seq r)
               :when (s/starts-with? line "\t")]
         (when-let [[_ wmid] (re-find re-wmid line)]
           (let [wmid (str wmid)
                 photos (parse-photos line)
                 dir (io/file PHOTO-REPOSITORY wmid)]
             (when (seq photos)
               (.mkdirs dir)
               (doseq [url photos
                       :let [fname (last (s/split url #"/"))
                             file (io/file dir fname)]]
                 (when-not (.exists file)
                   (try
                     (with-open [in (io/input-stream url)]
                       (io/copy in file))
                     (catch Exception _
                       ;; не валим процесс из-за одной фотки
                       nil)))))))))
   true)))

;; =============================================================================
;; Параллельная очередь: indexes.tree -> houses_wikimapia.tree (workers + rate limit)
;;
;; Зачем:
;; - тысячи объектов
;; - не держим всё в памяти (bounded inflight)
;; - умеем resume
;; - один поток записи (без порчи файла)
;; - (опционально) атомарная замена файла через temp + move
;; - порядок записей сохраняется как в indexes.tree (буфер максимум max-inflight)
;; =============================================================================

(defn- make-rate-limiter
  "Глобальный rate limiter. rps=nil/<=0 => без лимита.
   Возвращает (fn [] ...) — вызвать перед каждым HTTP."
  [rps]
  (if (and rps (pos? (double rps)))
    (let [interval-ns (long (/ 1000000000.0 (double rps)))
          next-ns (atom (System/nanoTime))]
      (fn []
        (let [now (System/nanoTime)
              slot (loop []
                     (let [cur @next-ns
                           t   (if (> cur now) cur now)
                           n   (+ t interval-ns)]
                       (if (compare-and-set! next-ns cur n) t (recur))))
              wait-ns (- slot now)]
          (when (pos? wait-ns)
            ;; миллисекундной точности достаточно, важнее не долбить API
            (Thread/sleep (long (Math/ceil (/ wait-ns 1000000.0))))))))
    (fn [] nil)))

(defn- copy-file! [src dst]
  (ensure-parent-dirs! dst)
  (with-open [in  (io/input-stream (io/file src))
              out (io/output-stream (io/file dst))]
    (io/copy in out))
  dst)

(defn- move-replace! [src dst]
  (let [srcp (.toPath (io/file src))
        dstp (.toPath (io/file dst))]
    (try
      (java.nio.file.Files/move
        srcp dstp
        (into-array java.nio.file.CopyOption
                    [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                     java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
      (catch Throwable _
        (java.nio.file.Files/move
          srcp dstp
          (into-array java.nio.file.CopyOption
                      [java.nio.file.StandardCopyOption/REPLACE_EXISTING]))))
    dst))

(defn build-houses-wikimapia-par!
  "Параллельный потоковый парсинг.

  По умолчанию:
    - читает facts/houses/indexes.tree
    - качает данные из Wikimapia
    - пишет facts/houses/houses_wikimapia.tree (tabtree-строки)

  Опции (важные):
    :workers         кол-во воркеров (default 6)
    :rps             глобальный лимит запросов/сек (default 2.0)
    :max-inflight    максимум задач «в воздухе» (default workers*4)
    :resume?         пропускать уже записанные house-id (default true)
    :atomic?         писать во временный файл и заменить основной в конце (default false)
    :throttle-ms     доп. пауза после каждого результата (default 0; обычно не нужно при rps)
    :limit           ограничение по количеству объектов (для теста)
    :dump-full-edn?  писать построчный полный EDN-дамп в _generated/wikimapia_houses_full.edn (default true)
    :flush-every     flush writer каждые N строк (default 50)

  Возвращает summary-map.
  "
  ([] (build-houses-wikimapia-par! {}))
  ([{:keys [indexes-file out-file header-line resume? limit
            workers rps max-inflight atomic?
            throttle-ms dump-full-edn? flush-every]
     :or   {indexes-file HOUSES-INDEXES-TREE
            out-file HOUSES-WIKIMAPIA-TREE
            header-line "processed_houses +a:Здание"
            resume? true
            workers 6
            rps 2.0
            atomic? false
            throttle-ms 0
            dump-full-edn? true
            flush-every 50}}]
   (let [pairs0 (read-houses-indexes indexes-file)
         pairs0 (if (number? limit) (subvec pairs0 0 (min (count pairs0) (int limit))) pairs0)
         already (when resume? (existing-house-ids out-file))
         pairs (->> pairs0
                    (remove (fn [{:keys [house-id]}]
                              (and resume? already (contains? already house-id))))
                    vec)
         skipped (- (count pairs0) (count pairs))
         total (count pairs0)
         todo  (vec (map-indexed (fn [idx m] (assoc m :idx idx)) pairs))
         submit-total (count todo)
         max-inflight (or max-inflight (* (max 1 (int workers)) 4))
         acquire! (make-rate-limiter rps)

         tmp-file (when atomic? (str out-file ".tmp"))
         real-out (if atomic? tmp-file out-file)]

     (ensure-parent-dirs! real-out)
     (ensure-parent-dirs! WIKIMAPIA-ERRORS-EDN)
     (ensure-parent-dirs! WIKIMAPIA-FULL-DUMP-EDN)

     (when atomic?
       (let [f (io/file out-file)]
         (if (.exists f)
           (copy-file! out-file real-out)
           (ensure-tabtree-header! real-out header-line))))
     (when-not atomic?
       (ensure-tabtree-header! real-out header-line))

     (let [pool (java.util.concurrent.Executors/newFixedThreadPool (int workers))
           cs   (java.util.concurrent.ExecutorCompletionService. pool)
           ^java.util.HashMap buffer (java.util.HashMap.)]

       (let [summary
             (try
               (with-open [w (io/writer real-out :encoding "UTF-8" :append true)
                           werr (io/writer WIKIMAPIA-ERRORS-EDN :encoding "UTF-8" :append true)
                           wfull (io/writer WIKIMAPIA-FULL-DUMP-EDN :encoding "UTF-8" :append true)]

                 (letfn [(submit! [{:keys [idx house-id wm-id]}]
                           (.submit cs
                                    ^java.util.concurrent.Callable
                                    (reify java.util.concurrent.Callable
                                      (call [_]
                                        (acquire!)
                                        (try
(let [m (id->edn wm-id)]
  (if (:error m)
    {:idx idx :house-id house-id :wm-id wm-id
     :ok false :fatal? (:fatal? m) :m m :error (:error m)}
    {:idx idx :house-id house-id :wm-id wm-id :ok true :m m}))
                                          (catch Throwable t
                                            {:idx idx :house-id house-id :wm-id wm-id :ok false
                                             :error (or (.getMessage t) (str t))
                                             :exception (str (class t))}))))))
                         (write-one! [{:keys [house-id wm-id ok m error exception]}]
                           (if (not ok)
                             (let [fatal? (boolean (:fatal? m))]
                               (.write werr (pr-str (assoc (or m {})
                                                           :house-id house-id
                                                           :wm-id wm-id
                                                           :error error
                                                           :exception exception
                                                           :fatal? fatal?)))
                               (.write werr "\n")
                               (if fatal? :fatal :error))
                             (do
                               (let [line (map->tabtree-line house-id (assoc m :wm-id wm-id))]
                                 (.write w (str line "\n"))
                                 (when dump-full-edn?
                                   (.write wfull (pr-str (assoc m :house-id house-id :wm-id wm-id)))
                                   (.write wfull "\n"))
                                 :ok))))
                         (drain-ready! [next-idx]
                           (loop [n next-idx
                                  wrote 0
                                  errs 0
                                  fatal? false]
                             (if (.containsKey buffer n)
                               (let [res (.remove buffer n)
                                     status (write-one! res)]
                                 (recur (inc n)
                                        (inc wrote)
                                        (+ errs (if (#{:error :fatal} status) 1 0))
                                        (or fatal? (= status :fatal))))
                               {:next n :wrote wrote :errs errs :fatal? fatal?})))
                         (take-store! []
                           (let [fut (.take cs)
                                 res (.get fut)]
                             (.put buffer (:idx res) (dissoc res :idx))
                             res))]

                   (loop [i 0
                          submitted 0
                          completed 0
                          done 0
                          errors 0
                          next-idx 0]
                     (cond
                       (and (>= i submit-total) (>= completed submit-total))
                       (let [{:keys [next wrote errs fatal?]} (drain-ready! next-idx)]
                         (when (and flush-every (pos? (int flush-every))) (.flush w))
                         {:total total
                          :submitted submit-total
                          :done (+ done wrote)
                          :skipped skipped
                          :errors (+ errors errs)
                          :out-file out-file
                          :atomic? atomic?
                          :aborted? fatal?
                          :reason (when fatal? :rate-limit)})

                       (and (< i submit-total)
                            (>= (- submitted completed) max-inflight))
                       (do
                         (take-store!)
                         (let [completed (inc completed)
                               {:keys [next wrote errs fatal?]} (drain-ready! next-idx)
                               done (+ done wrote)
                               errors (+ errors errs)]
                           (if fatal?
                             (do
                               (binding [*out* *err*]
                                 (println (format "ABORT: Wikimapia rate-limit/throttle. Details: %s" WIKIMAPIA-HTTP-LOG)))
                               {:total total
                                :submitted submit-total
                                :done done
                                :skipped skipped
                                :errors errors
                                :out-file out-file
                                :atomic? atomic?
                                :aborted? true
                                :reason :rate-limit})
                             (do
                               (when (and flush-every (pos? (int flush-every)) (zero? (mod (max 1 done) (int flush-every))))
                                 (.flush w))
                               (when (pos? (long throttle-ms)) (Thread/sleep (long throttle-ms)))
                               (recur i submitted completed done errors next)))))

                       (< i submit-total)
                       (do
                         (submit! (nth todo i))
                         (recur (inc i) (inc submitted) completed done errors next-idx))

                       :else
                       (do
                         (take-store!)
                         (let [completed (inc completed)
                               {:keys [next wrote errs fatal?]} (drain-ready! next-idx)
                               done (+ done wrote)
                               errors (+ errors errs)]
(if fatal?
  (do
    (binding [*out* *err*]
      (println (format "ABORT: Wikimapia rate-limit/throttle. Details: %s" WIKIMAPIA-HTTP-LOG)))
    {:total total
     :submitted submit-total
     :done done
     :skipped skipped
     :errors errors
     :out-file out-file
     :atomic? atomic?
     :aborted? true
     :reason :rate-limit})
  (do
    (when (and flush-every (pos? (int flush-every)) (zero? (mod (max 1 done) (int flush-every))))
      (.flush w))
    (when (pos? (long throttle-ms)) (Thread/sleep (long throttle-ms)))
    (recur i submitted completed done errors next)))))))))

               (finally
                 (.shutdown pool)
                 (.awaitTermination pool 10 java.util.concurrent.TimeUnit/SECONDS))))]

         (when atomic?
           (move-replace! real-out out-file))

         (assoc summary :ok true))))))
