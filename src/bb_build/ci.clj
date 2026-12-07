(ns bb-build.ci
  "Render the managed CI workflow templates into a repo, and report drift.

  The templates in resources/bb_build/templates are the only place a CI action
  version is written. `sync-task` renders them into a repo's workflow directory
  (a dry run prints a diff and writes nothing unless --write); `drift-task`
  fails when a managed copy differs from its template, or when any workflow in
  the repo pins an action at a major below the template's.

  A repo that needs a step the template does not carry says so in its
  version.edn under `:ci` (see bb-build.ci.knobs). A template marks the region
  of such a step with the marker pairs below; the renderer keeps it when the
  condition holds and drops the whole block when it does not. The rendered copy
  is therefore a pure function of (template, the repo's :ci map, repo facts),
  and ci:drift renders the same way before comparing hashes, so a repo with
  knobs is still byte-checked.

  `render`, `render-with`, `action-majors`, `floors-for`, `drift-findings` and
  `unified-diff` are pure functions over strings. Only the task fns read and
  write files."
  (:require [babashka.cli :as cli]
            [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [bb-build.ci.knobs :as knobs]))

;; -- how a template expresses a condition ----------------------------------

(def marker-open "<!-- ci:if")
(def marker-else "<!-- ci:else -->")
(def marker-close "<!-- ci:endif -->")

;; -- what a forge looks like on disk ---------------------------------------

(def dirs
  "The workflow directory each place keeps its live workflows in. The DIRECTORY
  is one axis; which release template to render is another (see `publish-kind`
  in bb-build.ci.knobs) and the release mode a third (see `release-mode`).
  Keeping them apart is what lets a repo whose live workflows are under .github
  release with the Gitea rolling model, which is hive-knowledge's shape."
  {:github ".github/workflows"
   :gitea  ".gitea/workflows"})

(def publish-forge
  "Which release template a --forge shorthand selects. `--forge` is only a
  convenience: it names the directory AND the publish family at once, and
  either half can be overridden with --dir or --publish. The direction is
  forge -> publish, NOT the reverse."
  {:github :clojars
   :gitea  :gitea})

(def templates
  "Managed file id to the template resource family. :release resolves through
  the repo's publish kind and release mode; :staging-gate is one file, shared
  by both forges."
  {:staging-gate {:name "staging-gate.yml"
                  :resource "bb_build/templates/staging-gate.yml"}
   :release      {:name "release.yml"
                  :clojars  "bb_build/templates/release-clojars.yml"
                  :gitea    {:pinned  "bb_build/templates/release-gitea.yml"
                             :rolling "bb_build/templates/release-gitea-rolling.yml"}}})

(def action-floors
  "The lowest action major a hive workflow may pin, by action. The templates
  pin every one of these; the entries exist so drift also covers an action a
  hand-written workflow uses and no template does."
  {"actions/checkout"            7
   "actions/setup-java"          6
   "actions/cache"               6
   "actions/setup-node"          7
   "actions/upload-artifact"     7
   "softprops/action-gh-release" 3
   "DeLaGuardo/setup-clojure"    13})

;; -- pure: rendering --------------------------------------------------------

(defn- strip-trailing-newlines [s]
  (loop [s s]
    (if (str/ends-with? s "\n")
      (recur (subs s 0 (dec (count s))))
      s)))

(defn render-plain
  "The bytes a managed workflow is written with when the repo has no :ci key.
  Pure. Only normalises line endings and the trailing newline, so every repo
  gets a byte-identical copy."
  [template-text]
  (-> template-text
      (str/replace "\r\n" "\n")
      (str/replace "\r" "\n")
      strip-trailing-newlines
      (str "\n")))

(defn- marker-condition
  "The condition a marker line names, as a keyword, or nil when the line is
  not a marker. `<!-- ci:if :changelog -->` gives :changelog. Pure."
  [line]
  (let [t (str/trim line)]
    (when (str/starts-with? t marker-open)
      (let [rest-line (str/trim (subs t (count marker-open)))]
        (when-let [i (str/index-of rest-line "-->")]
          (let [body (str/trim (subs rest-line 0 i))]
            (when (str/starts-with? body ":")
              (keyword (subs body 1)))))))))

(defn- interpolate
  "Substitute `{{token}}` occurrences in `text` from the token map. An unknown
  token is left as written, so a template typo is visible in the diff rather
  than silently emptied. Pure."
  [text tokens]
  (reduce (fn [acc [k v]]
            (str/replace acc (str "{{" (name k) "}}") (str v)))
          text
          (sort-by (comp name key) tokens)))

(defn parse-template
  "Split a template into lines tagged with the guards around them. Answers
  [{:line l :stack [{:cond kw :branch :then|:else} ...]} ...]: the stack is the
  enclosing blocks, outermost first, empty outside every block. A marker line
  is never emitted. Pure."
  [template-text]
  (let [lines (str/split-lines (str/replace template-text "\r\n" "\n"))]
    (loop [ls lines
           stack []
           acc []]
      (if-let [line (first ls)]
        (let [t (str/trim line)]
          (cond
            (marker-condition line)
            (recur (rest ls)
                   (conj stack {:cond (marker-condition line) :branch :then})
                   acc)

            (= t marker-else)
            (recur (rest ls)
                   (if (seq stack)
                     (conj (pop stack) (assoc (peek stack) :branch :else))
                     stack)
                   acc)

            (= t marker-close)
            (recur (rest ls) (if (seq stack) (pop stack) stack) acc)

            :else
            (recur (rest ls) stack (conj acc {:line line :stack (vec stack)}))))
        acc))))

(defn- line-kept?
  "Whether a parsed line survives its guards, given the conditions in force.
  Every enclosing :then block needs its condition present; every :else needs it
  absent. Pure."
  [conditions-in-force {:keys [stack]}]
  (every? (fn [{:keys [cond branch]}]
            (if (= branch :else)
              (not (contains? conditions-in-force cond))
              (contains? conditions-in-force cond)))
          stack))

(defn render-with
  "The bytes a managed workflow is written with for a repo whose :ci map and
  facts are `settings`. Pure: a template plus a settings map, nothing read.

  A repo with no :ci key and no derived condition gets exactly `render-plain`,
  because every block is dropped and every token interpolates to its default."
  [template-text {:keys [conditions tokens]}]
  (let [kept (for [{:keys [line] :as parsed} (parse-template template-text)
                   :when (line-kept? conditions parsed)]
               (interpolate line tokens))]
    (render-plain (str/join "\n" kept))))

(defn render
  "The bytes a managed workflow is written with. Pure. One argument is the
  no-knob case: a template carrying no condition renders to itself."
  ([template-text] (render-plain template-text))
  ([template-text settings] (render-with template-text settings)))

(defn sha256
  "Lower-case hex SHA-256 of a string's UTF-8 bytes. Pure."
  [s]
  (let [d (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" %)
                    (.digest d (.getBytes ^String s "UTF-8"))))))

;; -- pure: parsing the action pins out of a workflow -----------------------

(defn- split-once
  "Split `s` at its first `delim` (a one-character string). Pure. [before
  after], or nil when `delim` is absent."
  [s delim]
  (when-let [i (str/index-of s delim)]
    [(subs s 0 i) (subs s (inc i))]))

(defn- split-spaces
  "`s` split on every space, with tabs read as spaces. Pure. No regex, and no
  clojure.string/split, whose second argument must be a Pattern."
  [s]
  (loop [s (str/replace (or s "") "\t" " ") parts [] cur ""]
    (if-let [c (first s)]
      (if (= c \space)
        (recur (subs s 1) (if (seq cur) (conj parts cur) parts) "")
        (recur (subs s 1) parts (str cur c)))
      (if (seq cur) (conj parts cur) parts))))

(defn- tokens [s] (remove str/blank? (split-spaces s)))

(defn- uses-value
  "The value of a `uses:` line (`- uses: x` or `uses: x`), trimmed, or nil."
  [line]
  (let [t (str/trim line)]
    (cond
      (str/starts-with? t "- uses:") (str/trim (subs t 7))
      (str/starts-with? t "uses:")   (str/trim (subs t 5))
      :else nil)))

(defn- major-of
  "The major number of a version ref: v7, v7.0.1 and 13.7.0 give 7, 7 and 13.
  nil for a ref with no leading number (a SHA, a docker ref, a local path).
  Pure."
  [ref]
  (let [head   (first (split-once ref "."))
        head   (or head ref)
        digits (if (str/starts-with? (str/lower-case head) "v")
                 (subs head 1)
                 head)]
    (and (seq digits) (parse-long digits))))

(defn action-ref
  "Parse one `uses:` value into {:action \"owner/name\" :major n}, or nil when
  it is not a pinned owner/name action. Pure: splits on whitespace, @ and . only."
  [value]
  (when (and (seq value) (not (str/includes? value "://")))
    (when-let [[action ref] (split-once (first (tokens value)) "@")]
      (let [major (and ref (major-of ref))]
        (when (and major (str/includes? action "/")
                   (not (str/starts-with? action ".")))
          {:action action :major major})))))

(defn action-majors
  "Map of action to the LOWEST major it is pinned at anywhere in
  `workflow-text`. Pure. A file pinning checkout at both v7 and v4 reports 4,
  because the lower pin is the one that needs raising."
  [workflow-text]
  (reduce (fn [acc line]
            (if-let [{:keys [action major]} (action-ref (uses-value line))]
              (update acc action (fn [old] (if old (min old major) major)))
              acc))
          {}
          (str/split-lines (or workflow-text ""))))

;; -- pure: drift ----------------------------------------------------------

(defn floors-for
  "The action floors in force: `action-floors`, raised by whatever the given
  template texts pin. Pure."
  [template-texts]
  (reduce (fn [acc text]
            (reduce (fn [acc [action major]]
                      (update acc action (fn [old] (if old (max old major) major))))
                    acc
                    (action-majors text)))
          action-floors
          template-texts))

(defn drift-findings
  "Pure. `expected` maps a managed workflow file name to its rendered text;
  `actual` maps every workflow file name present in the repo to its text (an
  absent managed file has no entry). One finding per problem:
  {:kind :missing|:differs :path name} for a managed copy, and
  {:kind :major :path name :action a :found n :wanted n} for any workflow
  pinning an action below its floor."
  [expected actual]
  (let [floors (floors-for (vals expected))]
    (vec
     (concat
      (for [[name text] expected
            :let  [have (get actual name)]
            :when (not= (sha256 text) (some-> have sha256))]
        (if have
          {:kind :differs :path name}
          {:kind :missing :path name}))
      (for [[name text] actual
            [action major] (action-majors text)
            :let  [wanted (get floors action)]
            :when (and wanted (< major wanted))]
        {:kind :major :path name :action action :found major :wanted wanted})))))

(defn finding-line
  "One printable line for a finding. Pure."
  [{:keys [kind path action found wanted]}]
  (case kind
    :missing (str path ": missing (no copy of the template)")
    :differs (str path ": differs from its template")
    :major   (str path ": " action " is pinned at v" found
                  ", the template pins v" wanted)))

;; -- pure: unified diff ---------------------------------------------------

(defn- lcs-table
  "Longest-common-subsequence lengths for two line vectors, keyed [i j] over
  the 1-based prefixes."
  [a b]
  (reduce (fn [tbl i]
            (reduce (fn [tbl j]
                      (assoc! tbl [i j]
                              (if (= (nth a (dec i)) (nth b (dec j)))
                                (inc (get tbl [(dec i) (dec j)] 0))
                                (max (get tbl [(dec i) j] 0)
                                     (get tbl [i (dec j)] 0)))))
                    tbl
                    (range 1 (inc (count b)))))
          (transient {})
          (range 1 (inc (count a)))))

(defn- diff-ops
  "[:eq line] / [:del line] / [:add line] ops turning `a` into `b`. Pure."
  [a b]
  (let [tbl (persistent! (lcs-table a b))]
    (loop [i (count a) j (count b) acc ()]
      (cond
        (and (zero? i) (zero? j)) (vec acc)
        (zero? i)                 (recur i (dec j) (cons [:add (nth b (dec j))] acc))
        (zero? j)                 (recur (dec i) j (cons [:del (nth a (dec i))] acc))
        (= (nth a (dec i)) (nth b (dec j)))
        (recur (dec i) (dec j) (cons [:eq (nth a (dec i))] acc))
        (>= (get tbl [(dec i) j] 0) (get tbl [i (dec j)] 0))
        (recur (dec i) j (cons [:del (nth a (dec i))] acc))
        :else (recur i (dec j) (cons [:add (nth b (dec j))] acc))))))

(defn- changed? [op] (not= :eq (first op)))

(defn- hunk-ranges
  "[{:start i :end n} ...] windows of `context` lines around each change,
  merging windows that touch. Pure."
  [ops context]
  (let [n (count ops)]
    (reduce (fn [ranges i]
              (let [start  (max 0 (- i context))
                    end    (min n (+ i context 1))
                    last-r (peek ranges)]
                (if (and last-r (<= start (:end last-r)))
                  (conj (pop ranges) (assoc last-r :end (max (:end last-r) end)))
                  (conj ranges {:start start :end end}))))
            []
            (keep-indexed (fn [i op] (when (changed? op) i)) ops))))

(defn- line-nums
  "The [old new] line numbers a hunk starting at index `upto` begins on. Pure."
  [ops upto]
  (reduce (fn [{:keys [o n]} op]
            (case (first op)
              :eq  {:o (inc o) :n (inc n)}
              :del {:o (inc o) :n n}
              :add {:o o :n (inc n)}))
          {:o 1 :n 1}
          (subvec ops 0 upto)))

(defn unified-diff
  "A unified diff of `old-text` to `new-text` at `path`, or \"\" when they are
  equal. Pure."
  [path old-text new-text]
  (if (= old-text new-text)
    ""
    (let [ops (diff-ops (str/split-lines old-text) (str/split-lines new-text))]
      (str "--- a/" path "\n"
           "+++ b/" path "\n"
           (apply str
                  (for [{:keys [start end]} (hunk-ranges ops 3)
                        :let [body (subvec ops start end)
                              {o :o n :n} (line-nums ops start)
                              oc (count (filter #(not= :add (first %)) body))
                              nc (count (filter #(not= :del (first %)) body))]]
                    (str "@@ -" o "," oc " +" n "," nc " @@\n"
                         (apply str
                                (for [[op line] body]
                                  (str (case op :eq " " :del "-" :add "+")
                                       line "\n"))))))))))

;; -- templates off the classpath ------------------------------------------

(defn- read-resource [path]
  (if-let [r (io/resource path)]
    (slurp r)
    (throw (ex-info (str "template not found on classpath: " path) {:path path}))))

(defn release-mode
  "The release model a repo is on, read from whether ./VERSION is tracked.
  A tracked VERSION is :pinned (bump, commit, tag); no VERSION is :rolling
  (0.{minor}.{git-count-revs}, no bump). Never guessed from a workflow body:
  the file is what build.clj reads at release time."
  [repo]
  (if (fs/regular-file? (fs/path repo "VERSION")) :pinned :rolling))

(defn- release-resource
  "The release template resource for a publish kind and release mode. Pure. A
  Clojars repo has one template, so its mode is irrelevant; a Gitea publish has
  a pinned and a rolling template and an unknown mode is refused rather than
  silently rendered as the other one."
  [publish mode]
  (let [r (get-in templates [:release publish])]
    (cond
      (string? r) r
      (map? r)    (or (get r mode)
                      (throw (ex-info (str "unknown release mode: " mode)
                                      {:publish publish :mode mode
                                       :known (vec (keys r))})))
      :else       (throw (ex-info (str "unknown publish kind: " publish)
                                  {:publish publish :known [:clojars :gitea]})))))

(defn template-resources
  "Managed file id -> classpath resource, for a repo whose publish kind is
  `publish` in release `mode`. Pure. :staging-gate is always present; :release
  is ABSENT (not nil) when the repo publishes nothing, so no nil ever reaches
  the classpath reader."
  [publish mode]
  (cond-> {:staging-gate (get-in templates [:staging-gate :resource])}
    (not= :none publish) (assoc :release (release-resource publish mode))))

(defn managed-names
  "Managed file id -> the file name it is written as. Pure."
  [publish]
  (cond-> {:staging-gate (get-in templates [:staging-gate :name])}
    (not= :none publish) (assoc :release (get-in templates [:release :name]))))

(defn rendered-templates
  "Managed file name -> rendered text, keyed by file name as ci:drift compares
  it.

  Arguments:
    [publish mode]                  the no-knob render
    [publish mode ci facts]         a repo with knobs and facts

  `ci` is validated first, and a knob a template has no marker or token for is
  refused for that template."
  ([publish mode] (rendered-templates publish mode nil nil))
  ([publish mode ci facts]
   (when (:managed ci)
     (throw (ex-info ":managed is not a render input; filter the ids first"
                     {:managed (:managed ci)})))
   (let [v (knobs/validate ci)]
     (when-not (:ok? v)
       (throw (ex-info (str "invalid :ci in version.edn: " (str/join "; " (:errors v)))
                       {:errors (:errors v)})))
     (let [ci (or (:ci v) {})]
       (into {}
             (for [[id resource] (template-resources publish mode)
                   :let [name (get (managed-names publish) id)
                         text (read-resource resource)
                         bad  (knobs/unhonoured ci id text)]]
               (if (seq bad)
                 (throw (ex-info (str ":ci " (str/join ", " (map pr-str bad))
                                      " not honoured by " (fs/file-name resource)
                                      " (" (clojure.core/name publish) ", "
                                      (clojure.core/name mode) ")")
                                 {:knobs bad :template resource}))
                 [name (render-with text (knobs/settings ci facts id))])))))))

;; -- the thin boundary: filesystem only below here -------------------------

(defn detect-dir-forge
  "The directory forge a repo's workflow directory shows: gitea when it has
  .gitea/workflows and no .github/workflows, else github. This is the DIRECTORY
  only; it says nothing about which release template applies."
  [repo]
  (if (and (fs/directory? (fs/path repo (dirs :gitea)))
           (not (fs/directory? (fs/path repo (dirs :github)))))
    :gitea
    :github))

(defn workflow-dir [repo forge] (fs/path repo (get dirs forge)))

(defn- workflow-file? [f]
  (let [n (str (fs/file-name f))]
    (and (fs/regular-file? f)
         (or (str/ends-with? n ".yml") (str/ends-with? n ".yaml")))))

(defn read-workflows
  "File name -> text for every workflow file in the repo's workflow directory
  ({} when it has none)."
  [repo forge]
  (let [dir (workflow-dir repo forge)]
    (if (fs/directory? dir)
      (into {} (for [f (fs/list-dir dir) :when (workflow-file? f)]
                 [(str (fs/file-name f)) (slurp (str f))]))
      {})))

(defn repo-ci
  "The :ci map a repo carries in its version.edn (nil when it has none). An
  unreadable version.edn throws."
  [repo]
  (:ci (knobs/read-version-edn repo)))

(def ^:private cli-spec
  ;; The directory flag is spelled --wf-dir, never --dir: babashka.process owns
  ;; :dir for the subprocess cwd, and a caller shelling out to `bb ci:sync`
  ;; would silently move both the repo and the cwd with one flag.
  {:forge  {:desc "shorthand: github | gitea (sets the workflow directory AND the release template)"
            :coerce :keyword}
   :wf-dir {:desc "which workflow directory holds the live workflows: github | gitea"
            :coerce :keyword}
   :publish {:desc "release template: clojars | gitea | none (default: version.edn :publish)"
             :coerce :keyword}
   :mode   {:desc "release mode: pinned | rolling (default: from a tracked VERSION)"
            :coerce :keyword}
   :write  {:desc "write the rendered files (default: print a diff only)" :coerce :boolean}
   :help   {:desc "show this help" :coerce :boolean}})

(defn- parse-target [argv]
  (let [{:keys [args opts]} (cli/parse-args (vec argv) {:spec cli-spec})]
    (assoc opts :repo (first args))))

(defn- known-flag!
  "Throw, naming the flag and the value, when `v` is given and is not in `known`."
  [flag v known]
  (when (and (some? v) (not (some #{v} known)))
    (throw (ex-info (str flag " " (pr-str v) " is not one of " (pr-str known))
                    {:flag flag :value v :known known}))))

(defn- plan-target*
  [repo {:keys [forge wf-dir publish mode]}]
  (known-flag! "--wf-dir" wf-dir [:github :gitea])
  (known-flag! "--forge" forge [:github :gitea])
  (known-flag! "--publish" publish [:clojars :gitea :none])
  (known-flag! "--mode" mode [:pinned :rolling])
  (let [facts     (knobs/repo-facts repo)
        known     (knobs/validate (repo-ci repo))
        _         (when-not (:ok? known)
                    (throw (ex-info (str "invalid :ci in version.edn: "
                                         (str/join "; " (:errors known)))
                                    {:errors (:errors known)})))
        ci        (or (:ci known) {})
        forge-dir (when forge (if (= :gitea forge) :gitea :github))
        row-dir   (or wf-dir forge-dir (detect-dir-forge repo))
        pub       (or publish (get publish-forge forge) (:publish facts))
        mode      (or mode (release-mode repo))
        all-ids   (keys (template-resources pub mode))
        names     (managed-names pub)
        allow     (:managed ci)]
    {:dir       row-dir
     :publish   pub
     :mode      mode
     :facts     facts
     :ci        ci
     :manifest  (into {}
                      (for [id all-ids
                            :when (or (nil? allow) (contains? allow id))]
                        [id (get names id)]))
     :unmanaged (if allow (vec (remove allow all-ids)) [])}))

(defn plan-target
  "Resolve the three independent axes for a repo, and say which managed file
  ids the repo lets us touch.

  The axes:
    :dir      where the live workflows are (.github or .gitea)
    :publish  which release template to render (:clojars, :gitea or :none)
    :mode     :pinned or :rolling

  `--forge` sets :dir and :publish together; an explicit --wf-dir or --publish
  overrides the half it names. Everything unspecified is derived from the repo:
  the directory from which workflow dir exists, :publish from version.edn,
  :mode from a tracked VERSION.

  `:managed` in the repo's :ci map is an allow-list of ids: absent means every
  id the repo's publish kind renders. Any error names the repo."
  [repo opts]
  (try (plan-target* repo opts)
       (catch clojure.lang.ExceptionInfo e
         (throw (ex-info (str repo ": " (ex-message e)) (assoc (ex-data e) :repo (str repo)) e)))))

(defn rendered-for
  "Managed file name -> rendered text for a resolved plan."
  [{:keys [publish mode ci facts manifest]}]
  (let [ci (dissoc ci :managed)
        v  (knobs/validate ci)]
    (when-not (:ok? v)
      (throw (ex-info (str "invalid :ci in version.edn: " (str/join "; " (:errors v)))
                      {:errors (:errors v)})))
    (let [ci (:ci v)
          all (rendered-templates publish mode ci facts)]
      ;; Filter to the managed allow-list, keeping the render itself a pure
      ;; function of (template, :ci, facts).
      (into {} (for [[name text] all
                     :when (some #(= name %) (vals manifest))]
                 [name text])))))

(defn- ok-dir? [repo]
  (if (fs/directory? repo)
    true
    (do (println (str "error: not a directory: " repo))
        (System/exit 2))))

(defn- describe-plan [{:keys [dir publish mode unmanaged]}]
  (str (name dir) ", " (name publish) ", " (name mode)
       (when (seq unmanaged)
         (str "; unmanaged: " (str/join "," (map name unmanaged))))))

(defn sync-repo
  "The dry-run sync of one repo: {:repo r :plan p :expected m :diffs {path diff}}
  or {:repo r :error msg}. Writes nothing."
  [repo opts]
  (try
    (if-not (fs/directory? repo)
      {:repo repo :error (str repo ": not a directory")}
      (let [plan     (plan-target repo opts)
            actual   (read-workflows repo (:dir plan))
            expected (rendered-for plan)
            copies   (filterv #(#{:missing :differs} (:kind %))
                              (drift-findings expected actual))]
        {:repo     repo
         :plan     plan
         :expected expected
         :diffs    (into (sorted-map)
                         (for [{:keys [path kind]} copies]
                           [path (unified-diff path
                                               (if (= :missing kind) "" (get actual path ""))
                                               (get expected path))]))}))
    (catch Exception e
      ;; A nil message must still be an error: sync-task reads a nil :error
      ;; as success.
      (let [msg (or (ex-message e) (.getName (class e)))]
        {:repo repo :error (if (str/starts-with? msg (str repo ": "))
                             msg
                             (str repo ": " msg))}))))

(defn resweep-lines
  "The re-sweep list for a set of sync results: one line per repo whose managed
  files would change, naming them, one per repo that could not be planned, and
  a count. Pure."
  [results]
  (let [changed (filter #(seq (:diffs %)) results)
        failed  (filter :error results)]
    (concat
     [(str "ci:sync: re-sweep list: " (count changed) " repo(s) would change, "
           (count failed) " refused")]
     (for [{:keys [repo diffs]} changed]
       (str "ci:sync: re-sweep: " repo " " (str/join "," (keys diffs))))
     (for [{:keys [repo error]} failed]
       ;; every :error already starts with the repo (plan-target, sync-repo)
       (str "ci:sync: re-sweep refused: " error)))))

(defn sync-task
  "ci:sync <repo-dir>... [--wf-dir github|gitea] [--publish clojars|gitea|none]
  [--mode pinned|rolling] [--forge github|gitea] [--write]:

  Render each managed template into each repo's workflow directory, printing a
  unified diff, then the re-sweep list: the repos whose managed files would
  change, and the repos that were refused. Writes only with --write, and only
  the files the repo's :ci :managed allow-list names. Exits 1 when any repo was
  refused."
  [argv]
  (let [{:keys [args opts]} (cli/parse-args (vec argv) {:spec cli-spec})
        {:keys [write help]} opts
        repos (vec args)]
    (when (or help (empty? repos))
      (println "usage: bb ci:sync <repo-dir>... [--wf-dir github|gitea] [--publish clojars|gitea|none] [--mode pinned|rolling] [--forge github|gitea] [--write]")
      (System/exit (if (empty? repos) 2 0)))
    (let [results (mapv #(sync-repo % opts) repos)]
      (doseq [{:keys [repo plan expected diffs error]} results]
        (cond
          error
          (println (str "ci:sync: error: " error))

          (empty? diffs)
          (println (str "ci:sync: " repo " (" (describe-plan plan) "): all "
                        (count expected) " managed workflows already match their templates"))

          :else
          (let [wf-dir (workflow-dir repo (:dir plan))]
            (println (str "ci:sync: " repo " (" (describe-plan plan) "): "
                          (count diffs) " managed file(s) to render"))
            (doseq [[_ diff] diffs] (print diff))
            (if write
              (do (fs/create-dirs wf-dir)
                  (doseq [[path _] diffs]
                    (spit (str (fs/path wf-dir path)) (get expected path))
                    (println (str "ci:sync: wrote " (fs/path wf-dir path)))))
              (println (str "ci:sync: " (count diffs)
                            " file(s) would change; re-run with --write to apply"))))))
      (doseq [l (resweep-lines results)] (println l))
      (when (some :error results)
        (System/exit 1)))))

(defn drift-task
  "ci:drift <repo-dir> [--wf-dir github|gitea] [--publish clojars|gitea|none]
  [--mode pinned|rolling] [--forge github|gitea]: print one line per finding
  and exit non-zero when the repo has drifted from the templates. Renders the
  repo's own :ci map and derived facts, so a repo with knobs is compared
  against the copy it should hold, not against a bare template."
  [argv]
  (let [{:keys [repo help]} (parse-target argv)]
    (when (or help (nil? repo))
      (println "usage: bb ci:drift <repo-dir> [--wf-dir github|gitea] [--publish clojars|gitea|none] [--mode pinned|rolling] [--forge github|gitea]")
      (System/exit (if (nil? repo) 2 0)))
    (ok-dir? repo)
    (let [[plan findings]
          (try (let [plan (plan-target repo (parse-target argv))]
                 [plan (drift-findings (rendered-for plan) (read-workflows repo (:dir plan)))])
               (catch clojure.lang.ExceptionInfo e
                 (println (str "ci:drift: error: " (ex-message e)))
                 (System/exit 1)))]
      (if (empty? findings)
        (println (str "ci:drift: " repo " (" (describe-plan plan) "): clean"))
        (do (doseq [x findings] (println (finding-line x)))
            (System/exit 1))))))
