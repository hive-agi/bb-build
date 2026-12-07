(ns bb-build.ci-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [bb-build.ci :as ci]
            [bb-build.ci.knobs :as knobs]
            [clj-yaml.core :as yaml]))

(def repo-root
  "The bb-build checkout the tests run in, so the real templates are exercised."
  (str (fs/parent (fs/parent (fs/parent (fs/absolutize *file*))))))

(defn- template-text [name]
  (slurp (str (fs/path repo-root "resources/bb_build/templates" name))))

(defn- ok-text [& args]
  (:out (apply p/sh {:continue true} "bb" args)))

(defn- sh-exit [& args]
  (:exit (apply p/sh {:continue true} "bb" args)))

;; ── fixture repo dirs, in a temp dir ────────────────────────────────────────

(defn- fixture
  "A temp repo dir holding a deps.edn and, per `files`, workflow files at
  <ci-dir>/<name>. Returns its path."
  [ci-dir files]
  (let [dir (str (fs/create-temp-dir {:prefix "bb-build-ci-"}))]
    (spit (str (fs/path dir "deps.edn")) "{:deps {}}")
    (fs/create-dirs (fs/path dir ci-dir))
    (doseq [[name text] files]
      (let [f (fs/path dir ci-dir name)]
        (fs/create-dirs (fs/parent f))
        (spit (str f) text)))
    (.addShutdownHook (Runtime/getRuntime) (Thread. #(fs/delete-tree dir)))
    dir))

(defn- write-version-edn!
  "Give `dir` a version.edn carrying `version-map`. Its :ci key is the knob map."
  [dir version-map]
  (spit (str (fs/path dir "version.edn")) (pr-str version-map))
  dir)

(defn- managed-into
  "Write every rendered template for `dir`'s own plan into its workflow dir, so
  a clean repo is one that already holds the copies it should hold."
  [dir ci-dir]
  (let [plan (ci/plan-target dir {})
        _    (when (= :pinned (:mode plan))
               (when-not (fs/exists? (fs/path dir "VERSION"))
                 (spit (str (fs/path dir "VERSION")) "0.1.0\n")))]
    (doseq [[name text] (ci/rendered-for (ci/plan-target dir {}))]
      (spit (str (fs/path dir ci-dir name)) text))
    dir))

;; ── pure core ──────────────────────────────────────────────────────────────

(defn- golden
  "The template text at the staging base 6d5aec6 (merge of PR 10, release-floor
  33b7ef9): the bytes every repo with no :ci key must still render."
  [name]
  (slurp (str (fs/path repo-root "test/bb_build/golden_6d5aec6" name))))

(defn- realistic-repo
  "A temp repo shaped like a hive library: version.edn, VERSION, CHANGELOG.md,
  a build.clj that names the changelog task, a bb.edn, src and test."
  [ci-dir version-map]
  (let [dir (fixture ci-dir {})]
    (write-version-edn! dir version-map)
    (spit (str (fs/path dir "VERSION")) "0.4.2\n")
    (spit (str (fs/path dir "CHANGELOG.md")) "# Changelog\n")
    (spit (str (fs/path dir "build.clj")) "(ns build)\n(defn changelog [_])\n")
    (spit (str (fs/path dir "bb.edn")) "{:tasks {test:bb {}}}\n")
    (fs/create-dirs (fs/path dir "src"))
    (fs/create-dirs (fs/path dir "test"))
    dir))

(deftest render-is-byte-identical-for-every-repo
  (testing "a template with no condition renders to itself"
    (is (= "a\nb\n" (ci/render-plain "a\nb")))
    (is (= "a\nb\n" (ci/render-plain "a\nb\n")))
    (is (= "a\nb\n" (ci/render-plain "a\r\nb\r\n"))))
  (testing "rendering is idempotent, so a second sync cannot change the file"
    (doseq [name ["staging-gate.yml" "release-clojars.yml"
                  "release-gitea.yml" "release-gitea-rolling.yml"]
            :let [text (template-text name)]]
      (is (= (ci/render-plain text) (ci/render-plain (ci/render-plain text))) name))))

(deftest a-repo-with-no-ci-key-renders-the-base-bytes
  (doseq [[ci-dir version-map pinned? release-golden]
          [[".github/workflows" {:lib 'x/y :publish :clojars} true "release-clojars.yml"]
           [".gitea/workflows" {:lib 'x/y :publish :gitea} true "release-gitea.yml"]
           [".gitea/workflows" {:lib 'x/y :publish :gitea} false "release-gitea-rolling.yml"]]]
    (let [dir (realistic-repo ci-dir version-map)
          _   (when-not pinned? (fs/delete (fs/path dir "VERSION")))
          out (ci/rendered-for (ci/plan-target dir {}))]
      (testing release-golden
        (is (= (ci/render-plain (golden "staging-gate.yml")) (get out "staging-gate.yml")))
        (is (= (ci/render-plain (golden release-golden)) (get out "release.yml")))))))

(deftest a-marker-block-is-kept-only-when-its-condition-holds
  (let [t "a\n<!-- ci:if :x -->\nb\n<!-- ci:endif -->\nc\n"]
    (testing "off: the block and its markers vanish"
      (is (= "a\nc\n" (ci/render-with t {:conditions #{} :tokens {}}))))
    (testing "on: the block is kept, the markers are not"
      (is (= "a\nb\nc\n" (ci/render-with t {:conditions #{:x} :tokens {}}))))))

(deftest an-else-branch-renders-when-the-condition-is-off
  (let [t "<!-- ci:if :x -->\nyes\n<!-- ci:else -->\nno\n<!-- ci:endif -->\n"]
    (is (= "yes\n" (ci/render-with t {:conditions #{:x} :tokens {}})))
    (is (= "no\n" (ci/render-with t {:conditions #{} :tokens {}})))))

(deftest tokens-interpolate-and-an-unknown-token-is-left-visible
  (is (= "run: clojure -M:test --skip-meta :live\n"
         (ci/render-with "run: clojure -M:test{{test-args}}\n"
                         {:conditions #{} :tokens {:test-args " --skip-meta :live"}})))
  (is (str/includes? (ci/render-with "x {{nope}}\n" {:conditions #{} :tokens {}})
                     "{{nope}}")))

(deftest action-pins-are-parsed-as-data
  (is (= {:action "actions/checkout" :major 7} (ci/action-ref "actions/checkout@v7")))
  (is (= {:action "actions/setup-java" :major 6} (ci/action-ref "actions/setup-java@v6.3.0")))
  (testing "a SHA pin, a docker ref and a local path are not owner/name majors"
    (is (nil? (ci/action-ref "actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1")))
    (is (nil? (ci/action-ref "docker://alpine:3.20")))
    (is (nil? (ci/action-ref "./.github/actions/x")))))

(deftest the-templates-pin-the-plan-targets
  (let [floors (ci/floors-for (vals (ci/rendered-templates :clojars :pinned)))]
    (is (= 7 (get floors "actions/checkout")))
    (is (= 6 (get floors "actions/setup-java")))
    (is (= 6 (get floors "actions/cache")))
    (is (= 13 (get floors "DeLaGuardo/setup-clojure")))))

;; ── the knob schema: closed, and never a version ───────────────────────────

(deftest the-schema-is-closed
  (is (:ok? (knobs/validate {})))
  (is (:ok? (knobs/validate {:apt ["vim" "tmux"]})))
  (testing "an unknown top-level key is refused, not ignored"
    (let [{:keys [ok? errors]} (knobs/validate {:java-version "25"})]
      (is (not ok?))
      (is (some #(str/includes? % "java-version") errors))))
  (testing "an unknown nested key under :test is refused too"
    (is (not (:ok? (knobs/validate {:test {:runner "kaocha"}}))))))

(deftest a-knob-never-carries-a-version
  (testing "a version-shaped value is refused even where the schema allows a string"
    (let [{:keys [ok? errors]} (knobs/validate {:apt ["ripgrep" "1.2.3"]})]
      (is (not ok?))
      (is (some #(str/includes? % "names a version") errors))))
  (testing "and so is one that hides in a nested map"
    (is (not (:ok? (knobs/validate {:gate-steps [{:name "x" :run "use 1.13.230"}]})))))
  (testing "a package name and a glob are not versions"
    (is (not (knobs/version-like? "fd-find")))
    (is (not (knobs/version-like? "synth/**")))
    (is (knobs/version-like? "1.12.7.1681")))
  (testing "a bare number is a count, not a version"
    (is (not (knobs/version-like? "4")))
    (is (:ok? (knobs/validate {:test {:args ["-n" "4"]}})))))

;; ── one fixture per knob, on and off ───────────────────────────────────────

(deftest the-test-args-knob-reaches-the-gate-and-the-release
  (testing "off: the gate runs the bare command"
    (is (= (ci/render-with (template-text "staging-gate.yml") (knobs/settings {} {} :staging-gate))
           (ci/render-with (template-text "staging-gate.yml")
                           (knobs/settings {:test {:args []}} {} :staging-gate)))))
  (testing "on: the words land on the gate's Test line"
    (is (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                       (knobs/settings {:test {:args ["--skip-meta" ":live"]}}
                                                       {} :staging-gate))
                       "main) clojure -M:test --skip-meta :live ;;")))
  (testing "on: and on the release's Test line, for a kaocha or cognitect runner"
    (is (str/includes? (ci/render-with (template-text "release-clojars.yml")
                                       (knobs/settings {:test {:args ["-m" "kaocha.runner"]}}
                                                       {} :release))
                       "clojure -M:test -m kaocha.runner")))
  (testing "the per-workflow override wins over :args"
    (is (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                       (knobs/settings {:test {:args ["A"] :gate-args ["B"]}}
                                                       {} :staging-gate))
                       "-M:test B ;;")))
  (testing "and :release-args does not leak into the gate"
    (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                            (knobs/settings {:test {:release-args ["ZZTOP"]}}
                                                            {} :staging-gate))
                            "ZZTOP")))))

(deftest the-changelog-step-is-opt-in
  (testing "off: no step, even in a repo that keeps a CHANGELOG.md"
    (let [dir (realistic-repo ".github/workflows" {:lib 'x/y :publish :clojars})]
      (is (not (str/includes? (get (ci/rendered-for (ci/plan-target dir {})) "release.yml")
                              "Regenerate changelog")))))
  (testing "on: the knob renders the step"
    (is (str/includes? (ci/render-with (template-text "release-clojars.yml")
                                       (knobs/settings {:changelog true} {} :release))
                       "clojure -T:build changelog"))))

(defn- bump-level-arg
  "The word after `bump :level` in a rendered release, with the dispatch
  expression replaced by `input` the way the runner substitutes it."
  [out input]
  (let [line (first (filter #(str/includes? % "bump :level ") (str/split-lines out)))
        word (subs line (+ (str/index-of line "bump :level ") (count "bump :level ")))]
    (str/replace word "${{ inputs.level || 'patch' }}" (or input "patch"))))

(deftest the-bump-level-knob-renders-a-keyword-hive-build-accepts
  (testing "off: :patch"
    (is (= :patch (read-string (bump-level-arg (ci/render-with (template-text "release-clojars.yml")
                                                               (knobs/settings {} {} :release))
                                               nil)))))
  (testing "true: every dispatch choice reads back as a keyword hive-build accepts"
    (let [out (ci/render-with (template-text "release-clojars.yml")
                              (knobs/settings {:bump-level true} {} :release))]
      (is (str/includes? out "options: [patch, minor, major]"))
      (doseq [input [nil "patch" "minor" "major"]]
        (is (contains? #{:patch :minor :major} (read-string (bump-level-arg out input))) input))))
  (testing "a fixed level renders that keyword and no dispatch input"
    (let [out (ci/render-with (template-text "release-gitea.yml")
                              (knobs/settings {:bump-level :minor} {} :release))]
      (is (= :minor (read-string (bump-level-arg out nil))))
      (is (not (str/includes? out "type: choice")))))
  (testing "any other value is refused, naming the repo and the value"
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojars :ci {:bump-level :huge}})
      (let [e (try (ci/plan-target dir {}) nil (catch Exception e e))]
        (is (some? e))
        (is (str/includes? (ex-message e) (str dir)))
        (is (str/includes? (ex-message e) ":huge"))))))

(deftest the-apt-knob-installs-packages-and-derives-the-fd-symlink
  (testing "off: no apt step"
    (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                            (knobs/settings {} {} :staging-gate))
                            "apt-get install"))))
  (testing "on: the packages are named, with no trailing blank line"
    (let [out (ci/render-with (template-text "staging-gate.yml")
                              (knobs/settings {:apt ["vim" "tmux"]} {} :staging-gate))]
      (is (str/includes? out "install -y --no-install-recommends vim tmux"))
      (is (not (str/includes? out "fdfind")) "no fd symlink without fd-find")))
  (testing "fd-find derives the fdfind symlink the search suites need"
    (is (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                       (knobs/settings {:apt ["ripgrep" "fd-find"]} {} :staging-gate))
                       "ln -sf \"$(command -v fdfind)\" /usr/local/bin/fd"))))

(deftest the-release-paths-knob-adds-trigger-globs
  (testing "off: only the stock paths"
    (is (not (str/includes? (ci/render-with (template-text "release-clojars.yml")
                                            (knobs/settings {} {} :release))
                            "synth/**"))))
  (testing "on: the extra globs join the trigger"
    (let [out (ci/render-with (template-text "release-clojars.yml")
                              (knobs/settings {:release-paths ["synth/**" "typed/**"]}
                                              {} :release))]
      (is (str/includes? out "      - 'synth/**'"))
      (is (str/includes? out "      - 'typed/**'")))))

(deftest the-babashka-load-knob-renders-a-require-check
  (testing "off: no load check"
    (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                            (knobs/settings {} {} :staging-gate))
                            "Loads under babashka"))))
  (testing "on: the -e forms read back as a require of the named namespaces"
    (let [out  (ci/render-with (template-text "staging-gate.yml")
                               (knobs/settings {:babashka-load ["hive.a" "hive.b"]}
                                               {} :staging-gate))
          line (first (filter #(str/includes? % "bb -cp") (str/split-lines out)))
          src  (subs line (+ 4 (str/index-of line "-e \"")) (str/last-index-of line "\""))
          form (read-string src)]
      (is (= '(require (quote hive.a) (quote hive.b)) form))))
  (testing "a name that is not a namespace symbol is refused"
    (is (not (:ok? (knobs/validate {:babashka-load ["hive.a\" x"]}))))))

(deftest the-extra-steps-knob-carries-a-repo-specific-gate-step
  (let [step {:name "Setup protoc" :run "sudo apt-get install -y protobuf-compiler"}]
    (testing "off: nothing"
      (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                              (knobs/settings {} {} :staging-gate))
                              "Setup protoc"))))
    (testing "on: the step is rendered in the gate"
      (let [steps (-> (ci/render-with (template-text "staging-gate.yml")
                                      (knobs/settings {:gate-steps [step]} {} :staging-gate))
                      yaml/parse-string :jobs vals first :steps)]
        (is (some #(= {:name "Setup protoc" :run "sudo apt-get install -y protobuf-compiler\n"} %)
                  steps))))
    (testing "and a release-only step does not appear in the gate"
      (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                              (knobs/settings {:release-steps [step]} {} :staging-gate))
                              "Setup protoc"))))))

(deftest an-extra-step-name-is-valid-yaml-whatever-it-holds
  (let [names  ["E2E: run" "say \"hi\" and 'bye'" "- leading dash" "# hash" "*star &amp" "back\\slash" "tab\there"]
        steps  (vec (map-indexed (fn [i n] {:name n :id (str "s" i ": x") :run "echo ok"}) names))]
    (doseq [[tpl wf k] [["staging-gate.yml" :staging-gate :gate-steps]
                        ["release-clojars.yml" :release :release-steps]
                        ["release-gitea.yml" :release :release-steps]
                        ["release-gitea-rolling.yml" :release :release-steps]]]
      (testing tpl
        (let [parsed (-> (ci/render-with (template-text tpl) (knobs/settings {k steps} {} wf))
                         yaml/parse-string :jobs vals first :steps)]
          (doseq [[i n] (map-indexed vector names)]
            (is (some #(and (= n (:name %)) (= (str "s" i ": x") (:id %))) parsed) n)))))))

(deftest the-licence-gate-does-not-require-a-build-clj
  (doseq [name ["staging-gate.yml" "release-clojars.yml"
                "release-gitea.yml" "release-gitea-rolling.yml"]]
    (testing name
      (let [out (ci/render-with (template-text name) (knobs/settings {} {} :release))]
        (is (str/includes? out "clojure -T:build verify-license :strict true"))
        (is (not (str/includes? out "build.clj"))
            "a :build alias with :ns-default hive-build.api has no build.clj")))))

;; ── the forge axes are independent ─────────────────────────────────────────

(deftest publish-kind-follows-version-edn-not-the-directory
  (is (= :clojars (knobs/publish-kind :clojars)))
  (is (= :clojars (knobs/publish-kind :clojars-aot)))
  (is (= :gitea (knobs/publish-kind :gitea)))
  (is (= :gitea (knobs/publish-kind :gitea-source)))
  (is (= :none (knobs/publish-kind :none)))
  (is (= :none (knobs/publish-kind nil))))

(deftest hive-knowledge-shape-github-dir-with-a-rolling-gitea-release
  ;; The repo this decoupling exists for: live workflows under .github, a
  ;; version.edn :publish :gitea, and no tracked VERSION.
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:lib 'x/y :publish :gitea})
    (let [plan (ci/plan-target dir {})]
      (is (= :github (:dir plan)) "the directory is where the live workflows are")
      (is (= :gitea (:publish plan)) "the template comes from version.edn :publish")
      (is (= :rolling (:mode plan)) "no VERSION, so rolling"))
    (testing "the rendered release is the Gitea ROLLING one, under .github"
      (let [out (get (ci/rendered-for (ci/plan-target dir {})) "release.yml")]
        (is (str/includes? out "ROLLING release"))
        (is (not (str/includes? out "Bump patch version")))))))

(deftest forge-is-a-shorthand-and-each-half-can-be-overridden
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :gitea})
    (testing "--forge github sets both halves"
      (let [plan (ci/plan-target dir {:forge :github})]
        (is (= :github (:dir plan)))
        (is (= :clojars (:publish plan)))))
    (testing "--forge gitea sets both halves"
      (let [plan (ci/plan-target dir {:forge :gitea})]
        (is (= :gitea (:dir plan)))
        (is (= :gitea (:publish plan)))))
    (testing "--forge github with --publish gitea splits the pair"
      (let [plan (ci/plan-target dir {:forge :github :publish :gitea})]
        (is (= :github (:dir plan)))
        (is (= :gitea (:publish plan)))))
    (testing "and --wf-dir overrides the directory half"
      (let [plan (ci/plan-target dir {:forge :github :wf-dir :gitea})]
        (is (= :gitea (:dir plan)))
        (is (= :clojars (:publish plan)))))))

(deftest a-publish-none-repo-manages-only-the-gate
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :none})
    (let [plan (ci/plan-target dir {})]
      (is (= :none (:publish plan)))
      (is (= ["staging-gate.yml"] (vals (:manifest plan)))))))

;; ── the :managed escape ────────────────────────────────────────────────────

(deftest managed-narrows-the-render-to-the-named-ids
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars :ci {:managed #{:staging-gate}}})
    (let [plan (ci/plan-target dir {})]
      (is (= ["staging-gate.yml"] (vals (:manifest plan))))
      (is (= [:release] (:unmanaged plan))))
    (testing "so a release body the repo owns is never rendered over"
      (is (not (contains? (ci/rendered-for (ci/plan-target dir {})) "release.yml"))))))

(deftest managed-release-only-leaves-the-gate-alone
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars :ci {:managed #{:release}}})
    (let [plan (ci/plan-target dir {})]
      (is (= ["release.yml"] (vals (:manifest plan))))
      (is (= [:staging-gate] (:unmanaged plan))))))

(deftest managed-is-refused-as-a-render-input
  (is (thrown? Exception (ci/rendered-templates :clojars :pinned
                                                {:managed #{:staging-gate}} {}))))

;; ── drift and sync over fixture repos ──────────────────────────────────────

(deftest a-clean-repo-passes
  (doseq [[ci-dir url-publish] [[".github/workflows" :clojars]
                                [".gitea/workflows" :gitea-pinned]]]
    (let [dir (fixture ci-dir {})]
      (if (= :gitea-pinned url-publish)
        (do (write-version-edn! dir {:publish :gitea})
            (spit (str (fs/path dir "VERSION")) "0.1.0\n"))
        (write-version-edn! dir {:publish :clojars :ci {}}))
      (managed-into dir ci-dir)
      (testing (str ci-dir " clean")
        (is (empty? (ci/drift-findings (ci/rendered-for (ci/plan-target dir {}))
                                       (ci/read-workflows dir (:dir (ci/plan-target dir {}))))))
        (is (= 0 (sh-exit "ci:drift" dir)))))))

(deftest a-knobbed-repo-drifts-clean-and-then-detects-a-lost-step
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars
                             :ci {:test {:args ["--skip-meta" ":live"]}
                                  :apt ["vim"]
                                  :changelog true}})
    (spit (str (fs/path dir "VERSION")) "0.1.0\n")
    (managed-into dir ".github/workflows")
    (testing "the rendered copy holds the knobs and drift is clean"
      (let [gate (slurp (str (fs/path dir ".github/workflows/staging-gate.yml")))]
        (is (str/includes? gate "clojure -M:test --skip-meta :live"))
        (is (str/includes? gate "vim")))
      (is (= 0 (sh-exit "ci:drift" dir))))
    (testing "and a hand edit is caught, so a repo with knobs is still byte-checked"
      (let [f (str (fs/path dir ".github/workflows/staging-gate.yml"))]
        (spit f (str (slurp f) "\n# hand-edited\n")))
      (is (= 1 (sh-exit "ci:drift" dir))))))

(deftest an-invalid-ci-map-is-refused-by-the-task-not-silently-ignored
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars :ci {:java-version "25"}})
    (is (= 1 (sh-exit "ci:drift" dir)))
    (spit (str (fs/path dir "VERSION")) "0.1.0\n")
    (is (= 1 (sh-exit "ci:sync" dir)))))

(defn- plan-error [dir]
  (try (ci/plan-target dir {}) nil (catch Exception e (ex-message e))))

(deftest a-bad-knob-or-version-edn-is-an-error-naming-repo-key-and-value
  (testing "an unknown knob key"
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojars :ci {:java-version "x"}})
      (let [msg (plan-error dir)]
        (is (str/includes? (str msg) (str dir)))
        (is (str/includes? (str msg) ":java-version"))
        (is (str/includes? (str msg) "\"x\"")))))
  (testing "an unknown :publish value"
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojar})
      (let [msg (plan-error dir)]
        (is (str/includes? (str msg) (str dir)))
        (is (str/includes? (str msg) ":publish"))
        (is (str/includes? (str msg) ":clojar")))))
  (testing "an unreadable version.edn"
    (let [dir (fixture ".github/workflows" {})]
      (spit (str (fs/path dir "version.edn")) "{:publish :clojars :ci {")
      (let [msg (plan-error dir)]
        (is (str/includes? (str msg) (str dir)))
        (is (str/includes? (str msg) "version.edn"))))))

(deftest a-knob-a-template-does-not-honour-is-refused-for-it
  (testing "the rolling release has no bump and no changelog step"
    (doseq [ci [{:bump-level true} {:bump-level :minor} {:changelog true}]]
      (is (thrown-with-msg? Exception #"not honoured"
                            (ci/rendered-templates :gitea :rolling ci {}))
          (pr-str ci))))
  (testing "every other knob is honoured by every template it applies to"
    (let [ci {:test {:args ["-n" "4"]} :apt ["vim"] :babashka-load ["hive.a"]
              :release-paths ["x/**"] :gate-steps [{:name "g" :run "true"}]
              :release-steps [{:name "r" :run "true"}]}]
      (doseq [[publish mode] [[:clojars :pinned] [:gitea :pinned] [:gitea :rolling]]]
        (is (map? (ci/rendered-templates publish mode ci {}))))
      (doseq [publish-mode [[:clojars :pinned] [:gitea :pinned]]]
        (is (map? (apply ci/rendered-templates
                         (conj publish-mode {:bump-level true :changelog true} {})))))))
  (testing "the gate refuses test args when the :test alias is an exec fn or a bb task"
    (let [out (ci/render-with (template-text "staging-gate.yml")
                              (knobs/settings {:test {:args ["-n" "4"]}} {} :staging-gate))]
      (is (str/includes? out "exec) echo \"version.edn :ci :test args"))
      (is (not (str/includes? out "exec) clojure -X:test ;;")))
      (is (str/includes? out "bb test is not given version.edn :ci :test args")))))

(deftest sync-without-write-changes-nothing
  (let [dir (fixture ".github/workflows" {"staging-gate.yml" "name: stale\n"})
        f   (str (fs/path dir ".github/workflows/staging-gate.yml"))
        out (ok-text "ci:sync" dir)]
    (is (= "name: stale\n" (slurp f)))
    (is (str/includes? out "--- a/staging-gate.yml"))
    (is (str/includes? out "re-run with --write"))))

(deftest sync-ends-with-the-re-sweep-list
  (let [stale (fixture ".github/workflows" {"staging-gate.yml" "name: stale\n"})
        clean (managed-into (fixture ".github/workflows" {}) ".github/workflows")
        bad   (fixture ".github/workflows" {})
        _     (write-version-edn! bad {:publish :clojar})
        res   (p/sh {:continue true} "bb" "ci:sync" stale clean bad)
        lines (str/split-lines (:out res))
        tail  (drop-while #(not (str/starts-with? % "ci:sync: re-sweep list:")) lines)]
    (is (= 1 (:exit res)) "a refused repo fails the run")
    (is (= (str "ci:sync: re-sweep list: 1 repo(s) would change, 1 refused") (first tail)))
    (is (= (str "ci:sync: re-sweep: " stale " staging-gate.yml") (second tail)))
    (is (str/starts-with? (nth tail 2) (str "ci:sync: re-sweep refused: " bad ": ")))
    (is (str/includes? (nth tail 2) ":clojar"))
    (is (= 3 (count tail)) "the clean repo is not on the list")))

(deftest sync-with-write-is-idempotent
  (let [dir (fixture ".github/workflows" {})
        f   (str (fs/path dir ".github/workflows/staging-gate.yml"))]
    (ok-text "ci:sync" dir "--write")
    (let [first-text (slurp f)]
      (is (= (get (ci/rendered-for (ci/plan-target dir {})) "staging-gate.yml") first-text))
      (is (str/includes? (ok-text "ci:sync" dir "--write")
                         "already match their templates"))
      (is (= 0 (sh-exit "ci:drift" dir))))))

(deftest an-unmanaged-file-is-never-touched
  (let [dir (managed-into (fixture ".github/workflows" {"notes.yml" "custom\n"})
                          ".github/workflows")]
    (ok-text "ci:sync" dir "--write")
    (is (= "custom\n" (slurp (str (fs/path dir ".github/workflows/notes.yml")))))))

;; ── second review Q5 M1: an unknown --wf-dir, an exception with no message ──

(deftest an-unknown-wf-dir-is-one-refusal-line-and-the-re-sweep-list-still-prints
  (let [dir (fixture ".github/workflows" {})
        res (p/sh {:continue true} "bb" "ci:sync" dir "--wf-dir" "foo")
        out (:out res)]
    (is (= 1 (:exit res)) "a refused repo fails the run")
    (is (not (str/includes? (str (:err res)) "Exception")) "no stack trace")
    (is (some #(and (str/starts-with? % (str "ci:sync: error: " dir ": "))
                    (str/includes? % "--wf-dir")
                    (str/includes? % ":foo"))
              (str/split-lines out))
        "one line naming the repo, the flag and the value")
    (is (str/includes? out "ci:sync: re-sweep list: 0 repo(s) would change, 1 refused"))))

(deftest drift-with-an-unknown-wf-dir-is-one-line-not-a-stack-trace
  (let [dir (fixture ".github/workflows" {})
        res (p/sh {:continue true} "bb" "ci:drift" dir "--wf-dir" "foo")]
    (is (= 1 (:exit res)))
    (is (= "" (str (:err res))) "no stack trace")
    (is (= [(str "ci:drift: error: " dir ": --wf-dir :foo is not one of [:github :gitea]")]
           (str/split-lines (:out res))))))

(deftest an-unknown-forge-is-refused-not-read-as-github
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars})
    (let [e (try (ci/plan-target dir {:forge :foo}) nil (catch Exception e e))]
      (is (some? e))
      (is (str/includes? (str (ex-message e)) "--forge")))))

(deftest a-sync-error-with-no-message-is-still-an-error-naming-the-class
  (let [dir (fixture ".github/workflows" {})]
    (with-redefs [ci/read-workflows (fn [& _] (throw (NullPointerException.)))]
      (let [{:keys [error] :as r} (ci/sync-repo dir {})]
        (is (contains? r :error))
        (is (string? error))
        (is (str/includes? (str error) "NullPointerException"))))))

;; ── second review Q5 M2: :test args and :apt are one shell word each ──────────

(def ^:private shell-probes
  "The second review's probes: a regex with shell metacharacters, a glob, a
  second command, and a single quote."
  ["-r" "(a|b)-test" ".*-test$" "x; echo PWNED" "it's"])

(defn- shell-words
  "The words bash reads from `words-src` (a fragment of a rendered shell line),
  expanded in a temp dir holding a file the glob probe would match. Returns
  {:exit n :words [..]}."
  [words-src]
  (let [dir (str (fs/create-temp-dir {:prefix "bb-build-shell-"}))]
    (try
      (spit (str (fs/path dir ".x-test$")) "")
      (let [{:keys [exit out]} (p/sh {:dir dir :continue true}
                                     "bash" "-c" (str "printf '%s\\n' " words-src))]
        {:exit exit :words (str/split-lines out)})
      (finally (fs/delete-tree dir)))))

(defn- after
  "The text of the first line of `text` holding `marker`, after `marker` and
  before `end` (or to the end of the line)."
  [text marker end]
  (let [line (first (filter #(str/includes? % marker) (str/split-lines text)))
        tail (subs line (+ (str/index-of line marker) (count marker)))]
    (if-let [i (and end (str/index-of tail end))] (subs tail 0 i) tail)))

(defn- yaml-strings
  "Every string anywhere in the parsed YAML of `text`."
  [text]
  (filter string? (tree-seq coll? seq (yaml/parse-string text))))

(deftest test-args-reach-the-shell-as-one-word-each
  (doseq [[tpl wf marker end] [["staging-gate.yml" :staging-gate "main) clojure -M:test" " ;;"]
                               ["staging-gate.yml" :staging-gate "-m cognitect.test-runner" " ;;"]
                               ["release-clojars.yml" :release "clojure -M:test" nil]
                               ["release-gitea.yml" :release "clojure -M:test" nil]
                               ["release-gitea-rolling.yml" :release "clojure -M:test" nil]]]
    (testing (str tpl " " marker)
      (let [out (ci/render-with (template-text tpl)
                                (knobs/settings {:test {:args shell-probes}} {} wf))]
        (is (some #(str/includes? % marker) (yaml-strings out)) "the render is still YAML")
        (is (= {:exit 0 :words shell-probes} (shell-words (after out marker end))))))))

(deftest apt-packages-reach-the-shell-as-one-word-each
  ;; :apt is validated to Debian package names, so the probes go through
  ;; settings directly: the quoting must hold even for a value validation
  ;; would refuse.
  (doseq [[tpl wf] [["staging-gate.yml" :staging-gate] ["release-clojars.yml" :release]]]
    (testing tpl
      (let [out (ci/render-with (template-text tpl)
                                (knobs/settings {:apt ["vim" "x; echo PWNED" "(a|b)"]} {} wf))]
        (is (some #(str/includes? % "--no-install-recommends") (yaml-strings out)))
        (is (= {:exit 0 :words ["vim" "x; echo PWNED" "(a|b)"]}
               (shell-words (after out "--no-install-recommends" nil))))))))

;; ── PR 12 review B1: a control character never reaches a rendered line ──────

(def ^:private control-probes
  "Values holding a control character: newline, carriage return, tab, NUL and
  escape. Each is refused at sync, never quoted."
  ["line1\nline2" "a\rb" "a\tb" (str "a" (char 0) "b") (str "a" (char 27) "[0mb") (str "a" (char 127) "b")])

(deftest a-control-character-in-a-test-arg-is-refused-at-sync-naming-repo-key-and-value
  (doseq [k [:args :gate-args :release-args]
          v control-probes]
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojars :ci {:test {k ["-n" v]}}})
      (let [msg (str (plan-error dir))]
        (testing (pr-str k v)
          (is (str/includes? msg (str dir)) "names the repo")
          (is (str/includes? msg (str (pr-str :test) " " (pr-str k))) "names the key")
          (is (str/includes? msg (knobs/show v)) "names the value, escaped")
          (is (str/includes? msg "control character")))))))

(deftest a-control-character-in-a-release-path-is-refused-at-sync
  (doseq [v control-probes]
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojars :ci {:release-paths [v]}})
      (let [msg (str (plan-error dir))]
        (is (str/includes? msg ":release-paths") (pr-str v))
        (is (str/includes? msg "control character") (pr-str v))))))

(deftest sync-of-a-newline-test-arg-is-a-refusal-not-a-would-change
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars :ci {:test {:args ["line1\nline2"]}}})
    (let [res (p/sh {:continue true} "bb" "ci:sync" dir)]
      (is (= 1 (:exit res)))
      (is (str/includes? (:out res) "re-sweep list: 0 repo(s) would change, 1 refused")))))

(def ^:private review-probes
  "Every :test value the PR 12 review probed, plus the control characters."
  (into ["(a|b)-test" ".*-test$" "x; echo PWNED" "it's" "say \"hi\"" "a`id`b" "$(id)"
         "-leading" "-n" "4" ":live" "" " "]
        control-probes))

(deftest every-probed-test-arg-is-refused-or-one-shell-word-in-yaml-that-parses
  (doseq [v review-probes
          [publish mode] [[:clojars :pinned] [:gitea :pinned] [:gitea :rolling]]]
    (let [ci {:test {:args [v]}}]
      (testing (pr-str publish mode v)
        (if-not (:ok? (knobs/validate ci))
          (is (some? (:errors (knobs/validate ci))))
          (let [out (ci/rendered-templates publish mode ci {})]
            (doseq [[name text] out
                    :let [lines (filter #(str/includes? % "-M:test") (str/split-lines text))]]
              (is (seq (yaml-strings text)) (str name " parses"))
              (doseq [l lines
                      :let [frag (if (str/includes? l " ;;") (after l "-M:test" " ;;") (after l "-M:test" nil))
                            frag (if (str/includes? frag "cognitect.test-runner")
                                   (after frag "cognitect.test-runner" nil)
                                   frag)]]
                (is (= {:exit 0 :words [v]} (shell-words frag)) (str name ": " l))))))))))

;; ── PR 12 review round 2 B2: an allow-list, printable ASCII only ─────────────

(defn- escaped
  "Reference rendering of a refused value in a message: double-quoted, with
  \\ \" \\n \\r \\t written as in Clojure and every other code unit outside
  0x20-0x7E as \\uXXXX, so the message itself stays one printable line."
  [s]
  (str "\""
       (apply str (map (fn [c]
                         (let [i (int c)]
                           (cond (= c \") "\\\""
                                 (= c \\) "\\\\"
                                 (= c \newline) "\\n"
                                 (= c \return) "\\r"
                                 (= c \tab) "\\t"
                                 (<= 0x20 i 0x7e) (str c)
                                 :else (format "\\u%04x" i))))
                       s))
       "\""))

(def ^:private unicode-probes
  "The round-2 review's line breaks (LS, PS, NEL) and other code points outside
  printable ASCII: a Latin letter, a zero-width space, a BOM and an emoji."
  ["a\u2028b" "a\u2029b" "a\u0085b" "caf\u00e9" "a\u200bb" "a\ufeffb" "a\ud83d\ude00b"])

(defn- first-bad-code-point [s]
  (first (filter #(not (<= 0x20 % 0x7e)) (map int (.toArray (.codePoints ^String s))))))

(defn- refusal-names? [msg dir key-text v]
  (and (str/includes? msg (str dir))
       (str/includes? msg key-text)
       (str/includes? msg (escaped v))
       (str/includes? msg (format "U+%04X" (first-bad-code-point v)))))

(deftest a-non-ascii-test-arg-is-refused-at-sync-naming-repo-key-and-escaped-value
  (doseq [k [:args :gate-args :release-args]
          v unicode-probes]
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojars :ci {:test {k ["-n" v]}}})
      (let [msg (str (plan-error dir))]
        (is (refusal-names? msg dir (str (pr-str :test) " " (pr-str k)) v) (str k " " (escaped v) ": " msg))))))

(deftest every-knob-interpolated-into-a-run-line-or-yaml-scalar-is-printable-ascii
  (doseq [v unicode-probes
          [label ci] [[":release-paths" {:release-paths [v]}]
                      [":babashka-load" {:babashka-load [(str "hive." v)]}]
                      [":gate-steps" {:gate-steps [{:name v :run "true"}]}]
                      [":gate-steps" {:gate-steps [{:name "n" :id v :run "true"}]}]
                      [":gate-steps" {:gate-steps [{:name "n" :run (str "echo " v)}]}]
                      [":release-steps" {:release-steps [{:name v :run "true"}]}]]]
    (let [dir (fixture ".github/workflows" {})]
      (write-version-edn! dir {:publish :clojars :ci ci})
      (let [msg (str (plan-error dir))]
        (is (and (str/includes? msg (str dir)) (str/includes? msg label)
                 (str/includes? msg (format "U+%04X" (first-bad-code-point v)))
                 (not (str/includes? msg v)))
            (str label " " (escaped v) ": " msg))))))

(deftest a-multi-line-step-run-body-is-still-accepted
  (is (:ok? (knobs/validate {:gate-steps [{:name "Setup" :run "set -e\nsudo apt-get update\n"}]}))))

(deftest sync-of-a-line-separator-arg-is-a-one-line-refusal
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars :ci {:test {:args ["a\u2028b"]}}})
    (let [res (p/sh {:continue true} "bb" "ci:sync" dir)]
      (is (= 1 (:exit res)))
      (is (str/includes? (:out res) "re-sweep list: 0 repo(s) would change, 1 refused"))
      (is (str/includes? (:out res) "\\u2028") "the code point is shown escaped")
      (is (not (str/includes? (:out res) "\u2028")) "and never raw"))))

(defn- random-string
  "A string of code points from a wide range: mostly printable ASCII, with
  control characters, the YAML line breaks, Latin-1, the BMP and the astral
  planes mixed in."
  [^java.util.Random rnd]
  (let [n (.nextInt rnd 9)]
    (apply str
           (repeatedly n
                       #(let [cp (case (.nextInt rnd 8)
                                   (0 1 2 3) (+ 0x20 (.nextInt rnd 95))
                                   4 (nth [0 9 10 13 27 127 0x85 0x2028 0x2029 0xfeff 0x200b] (.nextInt rnd 11))
                                   5 (+ 0x80 (.nextInt rnd 0x780))
                                   6 (let [c (.nextInt rnd 0x10000)] (if (<= 0xd800 c 0xdfff) 0x41 c))
                                   7 (+ 0x10000 (.nextInt rnd 0x100000)))]
                          (String. (Character/toChars cp)))))))

(deftest property-a-test-arg-is-refused-or-one-shell-word-in-yaml-that-parses
  (let [rnd (java.util.Random. 20261207)]
    (dotimes [_ 150]
      (let [v  (random-string rnd)
            ci {:test {:args ["-n" v]}}
            ok (:ok? (knobs/validate ci))]
        (if (or (not ok) (str/blank? v))
          (is (not ok) (str "accepted " (escaped v)))
          (let [text (get (ci/rendered-templates :clojars :pinned ci {}) "staging-gate.yml")
                line (first (filter #(str/includes? % "main) clojure -M:test") (str/split-lines text)))]
            (is (every? #(<= 0x20 (int %) 0x7e) v) (str "accepted non-ASCII " (escaped v)))
            (is (seq (yaml-strings text)) (str "YAML parses for " (escaped v)))
            (is (= {:exit 0 :words ["-n" v]} (shell-words (after line "-M:test" " ;;")))
                (escaped v))))))))

(deftest property-a-release-path-is-refused-or-read-back-exactly
  (let [rnd (java.util.Random. 7)]
    (dotimes [_ 150]
      (let [v  (random-string rnd)
            ci {:release-paths [v]}]
        (when (:ok? (knobs/validate ci))
          (is (every? #(<= 0x20 (int %) 0x7e) v) (str "accepted non-ASCII " (escaped v)))
          (is (some #{v} (yaml-strings (get (ci/rendered-templates :clojars :pinned ci {}) "release.yml")))
              (escaped v)))))))

(deftest apt-takes-debian-package-names-only
  (is (:ok? (knobs/validate {:apt ["vim" "fd-find" "libstdc++6" "g++"]})))
  (doseq [bad ["x; echo PWNED" "(a|b)" "vim tmux" "Vim" "-y" "pkg=1"]]
    (is (not (:ok? (knobs/validate {:apt [bad]}))) bad)))

(deftest a-plain-word-renders-unquoted
  (is (= " --skip-meta :live -n 4 hive.a-test/x"
         (knobs/test-args {:test {:args ["--skip-meta" ":live" "-n" "4" "hive.a-test/x"]}}
                          :staging-gate)))
  (is (= " vim fd-find" (:apt (:tokens (knobs/settings {:apt ["vim" "fd-find"]} {} :staging-gate))))))

(deftest a-release-path-holding-a-quote-is-valid-yaml
  (let [out (ci/render-with (template-text "release-clojars.yml")
                            (knobs/settings {:release-paths ["it's/**"]} {} :release))]
    (is (some #{"it's/**"} (yaml-strings out)))))

;; ── release floor (staging PR 10, 33b7ef9) ──────────────────────────────────

(defn- resolve-step-script
  "The shell of the 'Resolve release base from tags' step of `workflow-text`,
  dedented. Read out of the rendered template rather than kept as a second copy,
  so the test cannot pass against a script that drifted from the workflow."
  [workflow-text]
  (let [lines  (str/split-lines workflow-text)
        name-i (->> (map-indexed vector lines)
                    (filter (fn [[_ l]] (str/includes? l "name: Resolve release base from tags")))
                    ffirst)]
    (when (nil? name-i)
      (throw (ex-info "no 'Resolve release base from tags' step in the workflow" {})))
    (let [run-i  (->> (range (inc name-i) (count lines))
                      (filter (fn [i] (str/includes? (nth lines i) "run: |")))
                      first)
          indent (count (take-while #(= \space %) (nth lines run-i)))
          body   (->> (drop (inc run-i) lines)
                      (take-while (fn [l] (or (str/blank? l)
                                              (>= (count (take-while #(= \space %) l))
                                                  (+ indent 2))))))]
      (str/join "\n" (map (fn [l] (subs l (min (+ indent 2) (count l)))) body)))))

(defn- git-init-with-fixture!
  "Create a throwaway git repo at `dir` whose VERSION is `version`, commit it,
  and create a v* tag for each of `tags` (none is how the no-tag case is built).
  Returns `dir`."
  [dir version tags]
  (spit (str (fs/path dir "VERSION")) (str version "\n"))
  (let [git (fn [& args] (apply p/sh {:dir dir :continue true} "git" args))]
    (git "init" "-q" "-b" "main")
    (git "add" "VERSION")
    (git "commit" "-q" "-m" "init")
    (doseq [t tags] (git "tag" t)))
  dir)

(defn- resolve-release-base
  "Execute the rendered release-clojars.yml 'Resolve release base from tags'
  step's shell against a throwaway repo whose VERSION is `version` and whose
  tags are `tags`. Returns {:version \"x.y.z\" :bump \"true\"|\"false\"}. The
  step writes BUMP to $GITHUB_ENV, exactly as a runner would, so the test reads
  the same value the bump step's `if:` reads."
  [version tags]
  (let [dir   (str (fs/create-temp-dir {:prefix "bb-build-release-floor-"}))
        env   (str (fs/path dir "github-env"))
        script (str (fs/path dir "resolve.sh"))
        body  (resolve-step-script (get (ci/rendered-templates :clojars :pinned) "release.yml"))]
    (try
      (spit script body)
      (spit env "")
      (git-init-with-fixture! dir version tags)
      (let [{:keys [exit err out]} (p/sh {:dir dir :continue true
                                          :extra-env {"GITHUB_ENV" env}}
                                         "bash" script)]
        (when-not (zero? exit)
          (throw (ex-info (str "resolve step failed: " err) {:exit exit})))
        {:version (str/trim (slurp (str (fs/path dir "VERSION"))))
         :bump    (->> (str/split-lines (slurp env))
                       (some (fn [l] (second (str/split l #"=" 2)))))
         :log     (str/trim out)})
      (finally (fs/delete-tree dir)))))

(deftest a-floor-above-the-newest-tag-releases-exactly
  ;; RELEASE-FLOOR: VERSION is a floor. When it is STRICTLY above the newest
  ;; v* tag (or there is no tag), it IS the release: `bump :patch` always
  ;; increments, so a raised floor could never otherwise ship x.y.0.
  (testing "0.7.0 over tag v0.6.3 releases 0.7.0 and does not bump"
    (let [{:keys [version bump]} (resolve-release-base "0.7.0" ["v0.6.3"])]
      (is (= "0.7.0" version))
      (is (= "false" bump) "the bump step's `if:` must be off")))
  (testing "no tags at all releases VERSION as-is"
    (let [{:keys [version bump]} (resolve-release-base "0.1.0" [])]
      (is (= "0.1.0" version))
      (is (= "false" bump))))
  (testing "the step's echo says which branch it took"
    (is (str/includes? (:log (resolve-release-base "0.7.0" ["v0.6.3"]))
                       "releasing 0.7.0 exactly (no bump)"))
    (is (str/includes? (:log (resolve-release-base "0.6.0" ["v0.6.3"]))
                       "bumping patch on 0.6.3"))))

(deftest a-floor-at-or-below-the-newest-tag-still-bumps-the-patch
  (testing "0.6.0 under tag v0.6.3 bumps 0.6.3"
    (let [{:keys [version bump]} (resolve-release-base "0.6.0" ["v0.6.3"])]
      (is (= "0.6.3" version) "the base handed to the bump is the newest tag")
      (is (= "true" bump))))
  (testing "a floor EQUAL to the tag is not above it, so it bumps too"
    (let [{:keys [version bump]} (resolve-release-base "0.6.3" ["v0.6.3"])]
      (is (= "0.6.3" version))
      (is (= "true" bump)))))

(deftest the-floor-rule-renders-into-both-pinned-release-templates
  ;; Both pinned templates carry the same resolve-then-bump logic; a repo on
  ;; either forge must obey the floor rule, so the same step is rendered in
  ;; each. The rolling Gitea template has no floor and no bump, so it is out.
  (doseq [t ["release-clojars.yml" "release-gitea.yml"]]
    (let [body (slurp (clojure.java.io/resource (str "bb_build/templates/" t)))]
      (testing t
        (is (str/includes? body "if: env.BUMP == 'true'")
            "the bump step is guarded on the resolved BUMP")
        (is (str/includes? body "echo \"BUMP=$BUMP\" >> \"$GITHUB_ENV\"")
            "the resolve step publishes BUMP to the runner env")))))
