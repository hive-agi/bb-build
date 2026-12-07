(ns bb-build.ci.knobs
  "The :ci knob map a repo may carry in its version.edn: the closed malli
  schema it must satisfy, the facts that are DERIVED instead of knobbed, and
  the render settings a (knobs, facts) pair produces for one workflow.

  A knob is data and never a number that names a release of a tool. The schema
  is closed, so an unknown key is an error rather than a silent no-op, and
  `version-like?` refuses any value shaped like a version, so a knob can never
  become a second place a CI version is written. Versions live only in the
  templates under resources/bb_build/templates."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me]))

;; -- the schema ------------------------------------------------------------

(defn- non-blank? [s] (and (string? s) (not (str/blank? s))))

(defn- ns-name?
  "True when `s` is a dotted namespace name: letters, digits and . - _ ? ! * + < > =,
  not starting with a digit."
  [s]
  (and (string? s)
       (seq s)
       (not (<= (int \0) (int (first s)) (int \9)))
       ;; ASCII letters and digits only: Character/isLetterOrDigit also takes
       ;; every Unicode letter, and the name is rendered into a `run:` line.
       (every? #(or (<= (int \a) (int %) (int \z)) (<= (int \A) (int %) (int \Z))
                    (<= (int \0) (int %) (int \9)) (contains? (set ".-_?!*+<>=") %))
               s)))

(defn- debian-package?
  "True when `s` is a Debian package name: lower-case letters, digits and + . -,
  at least two characters, starting with a letter or digit (Debian Policy 5.6.1).
  Such a name is always one shell word."
  [s]
  (and (string? s)
       (>= (count s) 2)
       (let [c (first s)] (or (<= (int \0) (int c) (int \9)) (<= (int \a) (int c) (int \z))))
       (every? #(or (<= (int \0) (int %) (int \9)) (<= (int \a) (int %) (int \z))
                    (contains? #{\+ \. \-} %))
               s)))

;; -- the allow-list: printable ASCII ---------------------------------------
;;
;; Every knob string that the renderer puts into a `run:` line or a YAML
;; scalar is printable ASCII (0x20-0x7E). An allow-list, not a deny-list: a
;; newline, CR, NEL (U+0085), LS (U+2028) or PS (U+2029) ends a YAML line, and
;; no list of bad characters stays complete. A :run body may also hold a
;; newline, because it is rendered line by line into a `|` block.

(defn- printable-ascii? [c] (<= 0x20 (int c) 0x7e))

(defn- first-refused-code-point
  "The first code point of `s` outside the allow-list (printable ASCII, plus
  newline when `newline?`), or nil. Pure."
  [s newline?]
  (first (remove #(or (<= 0x20 % 0x7e) (and newline? (= % 10)))
                 (map int (.toArray (.codePoints ^String s))))))

(defn show
  "`v` as printed in a refusal: pr-str, with every code unit outside printable
  ASCII written as \\uXXXX, so the message is one printable line and an
  invisible character is visible. Pure."
  [v]
  (apply str (map (fn [c] (if (printable-ascii? c) (str c) (format "\\u%04x" (int c))))
                  (pr-str v))))

(defn- ascii-only
  "A malli :fn schema for the allow-list. The error names the first refused
  code point."
  [newline?]
  [:fn {:error/fn (fn [{:keys [value]} _]
                    (str "must be printable ASCII (0x20-0x7E" (when newline? ", and newline")
                         "; no control character, no non-ASCII), holds "
                         (if (string? value)
                           (format "U+%04X" (first-refused-code-point value newline?))
                           "a non-string")))}
   (fn [s] (and (string? s) (nil? (first-refused-code-point s newline?))))])

(def ^:private one-line
  "A string the renderer puts on one line: printable ASCII only."
  [:and :string (ascii-only false)])

(def ^:private string-vector
  "A vector of non-blank, one-line, printable-ASCII strings. The element type
  is deliberately open on CONTENT (a test argument, a path glob) and closed on
  SHAPE, so every element renders on the line it is put on."
  [:vector [:and :string
            (ascii-only false)
            [:fn {:error/message "must not be blank"} non-blank?]]])

(def schema
  "The whole of what a repo may say about its CI. Closed at every level: an
  unknown key here is a refusal, not a no-op, so a typo cannot silently drop a
  step. There is deliberately no key for a Java, Node, Clojure CLI, babashka,
  clj-kondo or action version: those are written in the templates and nowhere
  else."
  [:map {:closed true}
   ;; Which managed files ci:sync may write and ci:drift may judge. Absent
   ;; means both. A repo whose release shape is its own (a hand-written release
   ;; body, a pinned tool download) lists only what it lets us manage.
   [:managed {:optional true} [:set [:enum :staging-gate :release]]]

   ;; Extra words on the `clojure -M:test` command line. :gate-args and
   ;; :release-args override :args for one workflow, for a repo whose gate and
   ;; release run different slices of the suite.
   [:test {:optional true}
    [:map {:closed true}
     [:args         {:optional true} string-vector]
     [:gate-args    {:optional true} string-vector]
     [:release-args {:optional true} string-vector]]]

   ;; Render the `clojure -T:build changelog` step.
   [:changelog {:optional true} :boolean]

   ;; true: a workflow_dispatch level input (patch / minor / major) the bump
   ;; step reads. :patch, :minor or :major: the level every release bumps by.
   [:bump-level {:optional true} [:or :boolean [:enum :patch :minor :major]]]

   ;; apt package names the suite drives (vim, tmux, ripgrep, fd-find). Names
   ;; only: no option, no version pin, no shell text.
   [:apt {:optional true}
    [:vector [:and :string [:fn {:error/message "must be a Debian package name ([a-z0-9][a-z0-9+.-]+)"}
                            debian-package?]]]]

   ;; Extra `on.push.paths` globs for the release trigger.
   [:release-paths {:optional true} string-vector]

   ;; Namespaces that must load under babashka: the check that catches a
   ;; JVM-only class in an :import or a catch clause, which the JVM suite
   ;; cannot see.
   [:babashka-load {:optional true}
    [:vector [:and :string (ascii-only false) [:fn {:error/message "must be a namespace name"} ns-name?]]]]

   ;; Extra gate steps a repo needs before the suite runs. A vector of
   ;; {:name .. :run ..}, so the step body is DATA the repo owns while the
   ;; step's place in the pipeline is the template's. This is how a
   ;; repo-specific gate (Setup protoc, Tesseract and rsync, E2E) travels
   ;; through a template without the copy being hand-edited and without a
   ;; knob per step kind.
   [:gate-steps {:optional true}
    [:vector [:map {:closed true}
              [:name one-line]
              [:run [:and :string (ascii-only true)]]
              [:id {:optional true} one-line]]]]

   ;; The same, for the release workflow, run before the licence gate.
   [:release-steps {:optional true}
    [:vector [:map {:closed true}
              [:name one-line]
              [:run [:and :string (ascii-only true)]]
              [:id {:optional true} one-line]]]]])

;; -- the no-versions rule --------------------------------------------------

(defn- digit? [c]
  (and c (<= (int \0) (int c) (int \9))))

(defn version-like?
  "True when `s` holds a digit run, a dot and another digit run (1.12.7.1681,
  13.7.0, 2026.10.26). A bare number such as the 4 of `-n 4` is not a version.
  Pure, and a scan rather than a regex so it reads the same under babashka."
  [s]
  (let [n (count s)]
    (loop [i 0]
      (if (>= i n)
        false
        (if (digit? (nth s i))
          (let [j (loop [j i]
                    (if (and (< j n) (digit? (nth s j)))
                      (recur (inc j))
                      j))]
            (if (and (< (inc j) n)
                     (= \. (nth s j))
                     (digit? (nth s (inc j))))
              true
              (recur j)))
          (recur (inc i)))))))

(defn- strings-in
  "Every string anywhere in `x`, including map keys. Pure."
  [x]
  (cond (string? x) [x]
        (map? x)    (mapcat (fn [[k v]] (concat (strings-in k) (strings-in v))) x)
        (coll? x)   (mapcat strings-in x)
        :else       []))

(defn version-findings
  "The strings in a :ci map that look like a version, as printable lines. Pure."
  [ci]
  (for [s (strings-in ci) :when (version-like? s)]
    (str (show s) " names a version; a knob never carries one")))

;; -- validation ------------------------------------------------------------

(defn- error-line
  "One printable line for a malli error: the :ci key path, the value, and why."
  [{:keys [in value type] :as e}]
  (str (str/join " " (map pr-str (cons :ci in))) " " (show value) ": "
       (if (= type ::m/extra-key) "unknown key" (me/error-message e))))

(defn validate
  "Validate a :ci map. Answers {:ok? true :ci m} or
  {:ok? false :errors [line ...]}. Each error is one printable line naming the
  key and the value."
  [ci]
  (let [ci   (or ci {})
        errs (concat
              (when-not (m/validate schema ci)
                (map error-line (:errors (m/explain schema ci))))
              (version-findings ci))]
    (if (seq errs)
      {:ok? false :errors (vec errs)}
      {:ok? true :ci ci})))

;; -- facts: what is derived, never knobbed ---------------------------------

(defn read-version-edn
  "The map in the repo's version.edn, or nil when it has none. Throws, naming
  the file, when it cannot be read as an EDN map."
  [repo]
  (let [f (fs/path repo "version.edn")]
    (when (fs/regular-file? f)
      (let [v (try (edn/read-string (slurp (str f)))
                   (catch Exception e
                     (throw (ex-info (str f ": unreadable: " (ex-message e))
                                     {:file (str f)} e))))]
        (when-not (or (nil? v) (map? v))
          (throw (ex-info (str f ": not a map: " (pr-str v)) {:file (str f)})))
        v))))

(def publish-families
  "version.edn :publish value -> the release template family it selects. An
  absent :publish publishes nothing."
  {nil           :none
   :none         :none
   :clojars      :clojars
   :clojars-aot  :clojars
   :gitea        :gitea
   :gitea-source :gitea})

(defn publish-kind
  "Which release template a version.edn :publish selects: :clojars, :gitea or
  :none. Throws, naming the value, for any :publish not in `publish-families`.
  Pure."
  [publish]
  (if (contains? publish-families publish)
    (get publish-families publish)
    (throw (ex-info (str "version.edn :publish " (pr-str publish) " is not one of "
                         (pr-str (vec (remove nil? (keys publish-families)))))
                    {:publish publish}))))

(defn repo-facts
  "The facts a render reads from the repo.

  :version-file?   a tracked VERSION floor, so the release is PINNED
  :publish         the release template family version.edn names
  :github-dir? / :gitea-dir?  which workflow directory is live"
  [repo]
  (let [version-edn (read-version-edn repo)]
    {:version-file? (fs/regular-file? (fs/path repo "VERSION"))
     :publish       (publish-kind (:publish version-edn))
     :github-dir?   (fs/directory? (fs/path repo ".github" "workflows"))
     :gitea-dir?    (fs/directory? (fs/path repo ".gitea" "workflows"))}))

;; -- settings: knobs + facts -> what the renderer needs --------------------

(defn- shell-safe-char? [c]
  (or (Character/isLetterOrDigit (char c)) (contains? (set "_@%+=:,./-") c)))

(defn shell-word
  "`s` as exactly one POSIX shell word. A word made only of letters, digits and
  _ @ % + = : , . / - is left bare (so `-n 4` and `:live` render as written);
  anything else is single-quoted, with each ' written as '\\''. Pure."
  [s]
  (if (and (seq s) (every? shell-safe-char? s))
    s
    (str "'" (str/replace s "'" "'\\''") "'")))

(defn- join-args [xs]
  (if (seq xs) (str " " (str/join " " (map shell-word xs))) ""))

(defn test-args
  "The words appended to `clojure -M:test` in `workflow`, as a string with a
  leading space, or \"\". The per-workflow override wins over :args. Pure."
  [ci workflow]
  (let [t    (:test ci)
        own  (case workflow :staging-gate (:gate-args t) :release (:release-args t))
        args (or own (:args t))]
    (join-args args)))

(defn- fd-symlink
  "Debian installs fd as fdfind (a name clash with fdclone), so a suite that
  shells out to `fd` needs the symlink. Derived from the package list rather
  than declared, because it is a fact about the distro, not about the repo."
  [ci]
  (if (some #{"fd-find" "fd"} (:apt ci))
    "          sudo ln -sf \"$(command -v fdfind)\" /usr/local/bin/fd"
    ""))

(defn yaml-quote
  "`s` as a YAML double-quoted scalar. Pure."
  [s]
  (str "\""
       (apply str (map (fn [c]
                         (case c
                           \\ "\\\\"
                           \" "\\\""
                           \newline "\\n"
                           \return "\\r"
                           \tab "\\t"
                           (if (< (int c) 32) (format "\\x%02x" (int c)) (str c))))
                       s))
       "\""))

(defn- step-block
  "One extra step, at the indentation a `- name:` line carries inside a job's
  steps list. The run body is a `|` literal. Pure."
  [{:keys [name run id]}]
  (let [ind "      "
        body (str/join "\n" (map #(str "          " %) (str/split-lines run)))]
    (str ind "- name: " (yaml-quote name) "\n"
         (when id (str ind "  id: " (yaml-quote id) "\n"))
         ind "  run: |\n" body "\n")))

(defn extra-steps
  "The extra steps a workflow renders as text, or \"\" when it has none."
  [ci workflow]
  (let [steps (case workflow
                :staging-gate (:gate-steps ci)
                :release      (:release-steps ci))]
    (str/join "\n" (map step-block steps))))

(defn- bump-level-token [level]
  (cond (true? level)    ":${{ inputs.level || 'patch' }}"
        (keyword? level) (str level)
        :else            ":patch"))

(defn settings
  "The conditions a template block may test and the tokens it may interpolate,
  for one workflow, from the repo's :ci map and its facts. Pure. Every token
  interpolates to the template's own text when its knob is off."
  [ci facts workflow]
  (let [ci (or ci {})]
    {:conditions (cond-> #{}
                   (:changelog ci)                 (conj :changelog)
                   (true? (:bump-level ci))        (conj :bump-level)
                   (seq (:apt ci))                 (conj :apt)
                   (seq (:babashka-load ci))       (conj :babashka-load)
                   (seq (:release-paths ci))       (conj :release-paths)
                   (seq (test-args ci workflow))   (conj :test-args)
                   (seq (extra-steps ci workflow)) (conj :extra-steps))
     :tokens {:test-args         (test-args ci workflow)
              :apt               (join-args (:apt ci))
              :fd-symlink        (fd-symlink ci)
              ;; each glob is a YAML SINGLE-quoted scalar, where ' is written ''
              ;; (validation already refused any control character)
              :release-paths     (str/join "\n" (map #(str "      - '" (str/replace % "'" "''") "'") (:release-paths ci)))
              :extra-steps       (extra-steps ci workflow)
              :bump-level        (bump-level-token (:bump-level ci))
              :babashka-requires (str/join " " (map #(str "'" %) (:babashka-load ci)))}}))

(def ^:private knob-scope
  "Knob -> the workflows it is a knob of. A knob outside its scope does not
  apply to that workflow."
  {:changelog     #{:release}
   :bump-level    #{:release}
   :release-paths #{:release}
   :release-steps #{:release}
   :apt           #{:staging-gate :release}
   :test          #{:staging-gate :release}
   :gate-steps    #{:staging-gate}
   :babashka-load #{:staging-gate}})

(defn- needs
  "The template markers and tokens knob `k` needs to be honoured."
  [ci k workflow]
  (case k
    :changelog     ["<!-- ci:if :changelog -->"]
    :bump-level    (cond-> ["{{bump-level}}"]
                     (true? (:bump-level ci)) (conj "<!-- ci:if :bump-level -->"))
    :release-paths ["<!-- ci:if :release-paths -->" "{{release-paths}}"]
    :apt           ["<!-- ci:if :apt -->" "{{apt}}"]
    :babashka-load ["<!-- ci:if :babashka-load -->" "{{babashka-requires}}"]
    :test          (if (seq (test-args ci workflow)) ["{{test-args}}"] [])
    (:gate-steps :release-steps) ["<!-- ci:if :extra-steps -->" "{{extra-steps}}"]))

(defn unhonoured
  "The knobs in `ci` that apply to `workflow` but that `template-text` has no
  marker or token for, as a sorted vector. Pure."
  [ci workflow template-text]
  (vec (sort (for [[k v] (dissoc (or ci {}) :managed)
                   :when (and (some? v) (not (false? v))
                              (contains? (knob-scope k) workflow)
                              (not-every? #(str/includes? template-text %) (needs ci k workflow)))]
               k))))
