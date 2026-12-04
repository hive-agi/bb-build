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

(def ^:private string-vector
  "A vector of non-blank strings. The element type is deliberately open on
  CONTENT (a package name, a namespace, a path glob) and closed on SHAPE."
  [:vector [:and :string [:fn {:error/message "must not be blank"} non-blank?]]])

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

   ;; Render the `clojure -T:build changelog` step. Derived when the repo keeps
   ;; a CHANGELOG.md or its build.clj names the task, so a repo that already
   ;; regenerates one needs no knob.
   [:changelog {:optional true} :boolean]

   ;; A workflow_dispatch bump-level input (patch / minor / major), and the
   ;; bump step reading it.
   [:bump-level {:optional true} :boolean]

   ;; apt package names the suite drives (vim, tmux, ripgrep, fd-find).
   [:apt {:optional true} string-vector]

   ;; Extra `on.push.paths` globs for the release trigger.
   [:release-paths {:optional true} string-vector]

   ;; Namespaces that must load under babashka: the check that catches a
   ;; JVM-only class in an :import or a catch clause, which the JVM suite
   ;; cannot see.
   [:babashka-load {:optional true} string-vector]

   ;; Extra gate steps a repo needs before the suite runs. A vector of
   ;; {:name .. :run ..}, so the step body is DATA the repo owns while the
   ;; step's place in the pipeline is the template's. This is how a
   ;; repo-specific gate (Setup protoc, Tesseract and rsync, E2E) travels
   ;; through a template without the copy being hand-edited and without a
   ;; knob per step kind.
   [:gate-steps {:optional true}
    [:vector [:map {:closed true}
              [:name :string]
              [:run :string]
              [:id {:optional true} :string]]]]

   ;; The same, for the release workflow, run before the licence gate.
   [:release-steps {:optional true}
    [:vector [:map {:closed true}
              [:name :string]
              [:run :string]
              [:id {:optional true} :string]]]]])

;; -- the no-versions rule --------------------------------------------------

(defn- digit? [c]
  (and c (<= (int \0) (int c) (int \9))))

(defn- all-digits? [s]
  (and (seq s) (every? digit? s)))

(defn version-like?
  "True when `s` names a version: either a bare number (25), or a digit run, a
  dot and another digit run (1.12.7.1681, 13.7.0, 2026.10.26). Pure, and a scan
  rather than a regex so it reads the same under babashka."
  [s]
  (let [n (count s)]
    (or (all-digits? s)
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
              (recur (inc i))))))))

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
    (str "\"" s "\" names a version; a knob never carries one")))

;; -- validation ------------------------------------------------------------

(defn validate
  "Validate a :ci map. Answers {:ok? true :ci m} or
  {:ok? false :errors [line ...]}. Each error is one printable English line."
  [ci]
  (let [ci   (or ci {})
        errs (concat
              (when-not (m/validate schema ci)
                (let [h (me/humanize (m/explain schema ci))]
                  (for [[k v] h]
                    (str (name k) ": " (if (string? v)
                                         v
                                         (str/join "; " (map str (flatten [v]))))))))
              (version-findings ci))]
    (if (seq errs)
      {:ok? false :errors (vec errs)}
      {:ok? true :ci ci})))

;; -- facts: what is derived, never knobbed ---------------------------------

(defn- read-edn-file
  "The EDN in `f`, or nil when the file is absent or unreadable."
  [f]
  (when (fs/regular-file? f)
    (try (edn/read-string (slurp (str f)))
         (catch Exception _ nil))))

(defn publish-kind
  "Which release template a version.edn :publish selects: :clojars, :gitea or
  :none. The value is a keyword like :clojars, :clojars-aot, :gitea-source; the
  family is the part before the hyphen, so a repo that adds a variant does not
  need to be re-listed here. Pure."
  [publish]
  (let [n (when publish (name publish))]
    (cond (nil? n)                       :none
          (str/starts-with? n "clojars") :clojars
          (str/starts-with? n "gitea")   :gitea
          :else                          :none)))

(defn build-defines-changelog?
  "True when the build script's text names the `changelog` task."
  [text]
  (boolean (and text (str/includes? text "changelog"))))

(defn repo-facts
  "The facts a render reads, so a repo gets a step from what it IS rather than
  from what someone remembered to declare.

  :version-file?   a tracked VERSION floor, so the release is PINNED
  :publish         the release template family version.edn names
  :changelog?      the repo keeps a CHANGELOG.md (the hive build's `changelog`
                   task regenerates that file, so keeping it IS the signal),
                   or its own build.clj names the task
  :build-file?     deps.edn's :build alias is only runnable when build.clj is
                   there to resolve `clojure -T:build`; a repo can declare the
                   alias and ship no script (hive-self-steer did)
  :github-dir? / :gitea-dir?  which workflow directory is live"
  [repo]
  (let [version-edn (read-edn-file (fs/path repo "version.edn"))
        build       (fs/path repo "build.clj")]
    {:version-file? (fs/regular-file? (fs/path repo "VERSION"))
     :publish       (publish-kind (:publish version-edn))
     :changelog?    (or (fs/regular-file? (fs/path repo "CHANGELOG.md"))
                        (build-defines-changelog?
                         (when (fs/regular-file? build) (slurp (str build)))))
     :build-file?   (fs/regular-file? build)
     :github-dir?   (fs/directory? (fs/path repo ".github" "workflows"))
     :gitea-dir?    (fs/directory? (fs/path repo ".gitea" "workflows"))}))

;; -- settings: knobs + facts -> what the renderer needs --------------------

(defn- join-args [xs]
  (if (seq xs) (str " " (str/join " " xs)) ""))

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

(defn- step-block
  "One extra step, at the indentation a `- name:` line carries inside a job's
  steps list. A multi-line `run` is emitted as a `|` literal so the YAML stays
  readable and the step keeps its own semantics. Pure."
  [{:keys [name run id]}]
  (let [ind "      "
        body (str/join "\n" (map #(str "          " %) (str/split-lines run)))]
    (str ind "- name: " name "\n"
         (when id (str ind "  id: " id "\n"))
         ind "  run: |\n" body "\n")))

(defn extra-steps
  "The extra steps a workflow renders as text, or \"\" when it has none."
  [ci workflow]
  (let [steps (case workflow
                :staging-gate (:gate-steps ci)
                :release      (:release-steps ci))]
    (str/join "\n" (map step-block steps))))

(defn settings
  "The conditions a template block may test and the tokens it may interpolate,
  for one workflow, from the repo's :ci map and its facts. Pure: no file is
  read here, so a render is a function of (template, :ci, facts) exactly as
  the plan requires.

  A token interpolates to the template's own default when the knob is off, so a
  no-knob render is the template byte for byte. `:bump-level` is only the LEVEL
  suffix, never the whole command, so the command itself stays readable in the
  template."
  [ci facts workflow]
  (let [ci (or ci {})]
    {:conditions (cond-> #{}
                   (or (:changelog ci) (:changelog? facts)) (conj :changelog)
                   (:bump-level ci)          (conj :bump-level)
                   (seq (:apt ci))            (conj :apt)
                   (seq (:babashka-load ci)) (conj :babashka-load)
                   (seq (:release-paths ci)) (conj :release-paths)
                   (seq (extra-steps ci workflow)) (conj :extra-steps))
     :tokens {:test-args         (test-args ci workflow)
              :apt               (if (seq (:apt ci)) (str " " (str/join " " (:apt ci))) "")
              :fd-symlink        (fd-symlink ci)
              :release-paths     (str/join "\n" (map #(str "      - '" % "'") (:release-paths ci)))
              :extra-steps       (extra-steps ci workflow)
              :bump-level        (if (:bump-level ci)
                                   "${{ inputs.level || 'patch' }}"
                                   ":patch")
              :babashka-requires (str/join " " (map #(str "'" % "'") (:babashka-load ci)))}}))
