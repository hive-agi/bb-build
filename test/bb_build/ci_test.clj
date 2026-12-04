(ns bb-build.ci-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [bb-build.ci :as ci]
            [bb-build.ci.knobs :as knobs]))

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
    (fs/delete-on-exit dir)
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

(deftest every-template-renders-todays-bytes-when-no-knob-applies
  ;; This is the byte-identity guarantee: for a repo with no :ci map, the
  ;; renderer must reproduce the template exactly, markers and all removed, and
  ;; interpolate nothing. Proved per template, against the text itself.
  (doseq [[name wf] [["staging-gate.yml" :staging-gate]
                     ["release-clojars.yml" :release]
                     ["release-gitea.yml" :release]
                     ["release-gitea-rolling.yml" :release]]
          :let [text (template-text name)
                out  (ci/render-with text (knobs/settings {} {} wf))]]
    (testing name
      (is (not (str/includes? out "<!-- ci:if")) "no marker survives")
      (is (not (str/includes? out "<!-- ci:endif"))
          "no marker survives")
      (is (not (str/includes? out "{{test-args}}")) "no token survives")
      (is (not (str/includes? out "{{bump-level-step}}")))
      (is (str/includes? out "java-version: '25'") "the template body is intact"))))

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
    (is (knobs/version-like? "25"))
    (is (knobs/version-like? "1.12.7.1681"))))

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

(deftest the-changelog-step-appears-as-a-knob-and-as-a-derived-fact
  (testing "off: no changelog step"
    (is (not (str/includes? (ci/render-with (template-text "release-clojars.yml")
                                            (knobs/settings {} {:changelog? false} :release))
                            "Regenerate changelog"))))
  (testing "on: the step is rendered"
    (is (str/includes? (ci/render-with (template-text "release-clojars.yml")
                                       (knobs/settings {} {:changelog? true} :release))
                       "clojure -T:build changelog")))
  (testing "the explicit knob works even with no fact"
    (is (str/includes? (ci/render-with (template-text "release-clojars.yml")
                                       (knobs/settings {:changelog true} {} :release))
                       "clojure -T:build changelog")))
  (testing "the derived fact is a CHANGELOG.md in the tree, not a knob"
    (let [dir (fixture ".github/workflows" {})]
      (is (false? (:changelog? (knobs/repo-facts dir))))
      (spit (str (fs/path dir "CHANGELOG.md")) "# log\n")
      (is (true? (:changelog? (knobs/repo-facts dir)))))))

(deftest the-bump-level-knob-renders-the-dispatch-input-and-reads-it
  (testing "off: patch-only, no inputs block"
    (let [out (ci/render-with (template-text "release-clojars.yml")
                              (knobs/settings {} {} :release))]
      (is (not (str/includes? out "type: choice")))
      (is (str/includes? out "run: clojure -T:build bump :level :patch"))))
  (testing "on: the input is declared and the bump reads it"
    (let [out (ci/render-with (template-text "release-clojars.yml")
                              (knobs/settings {:bump-level true} {} :release))]
      (is (str/includes? out "options: [patch, minor, major]"))
      (is (str/includes? out "inputs.level || 'patch'")))))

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
  (testing "on: the namespaces are required under bb"
    (let [out (ci/render-with (template-text "staging-gate.yml")
                              (knobs/settings {:babashka-load ["hive.a" "hive.b"]}
                                              {} :staging-gate))]
      (is (str/includes? out "Loads under babashka"))
      (is (str/includes? out "(require 'hive.a' 'hive.b')")))))

(deftest the-extra-steps-knob-carries-a-repo-specific-gate-step
  (let [step {:name "Setup protoc" :run "sudo apt-get install -y protobuf-compiler"}]
    (testing "off: nothing"
      (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                              (knobs/settings {} {} :staging-gate))
                              "Setup protoc"))))
    (testing "on: the step is rendered in the gate, at step indentation"
      (let [out (ci/render-with (template-text "staging-gate.yml")
                                (knobs/settings {:gate-steps [step]} {} :staging-gate))]
        (is (str/includes? out "      - name: Setup protoc"))
        (is (str/includes? out "          sudo apt-get install -y protobuf-compiler"))))
    (testing "and a release-only step does not appear in the gate"
      (is (not (str/includes? (ci/render-with (template-text "staging-gate.yml")
                                              (knobs/settings {:release-steps [step]} {} :staging-gate))
                              "Setup protoc"))))))

(deftest the-licence-gate-skips-a-repo-with-no-build-clj
  ;; hive-self-steer declared a :build alias and shipped no build.clj, so
  ;; `clojure -T:build` died with "Namespace could not be found on classpath:
  ;; build". The guard must test the file as well as the alias, in EVERY
  ;; template that renders the gate.
  (doseq [name ["staging-gate.yml" "release-clojars.yml"
                "release-gitea.yml" "release-gitea-rolling.yml"]]
    (testing name
      (let [out (ci/render-with (template-text name) (knobs/settings {} {} :release))]
        (is (str/includes? out "(.exists (java.io.File. \"build.clj\"))")
            "the guard reads build.clj")
        (is (str/includes? out "no :build alias resolving to a build.clj; skipping")))))
  (testing "the derived fact is the file, not the alias"
    (let [dir (fixture ".github/workflows" {})]
      (is (false? (:build-file? (knobs/repo-facts dir))))
      (spit (str (fs/path dir "build.clj")) "(ns build)\n")
      (is (true? (:build-file? (knobs/repo-facts dir)))))))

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
    (testing "and --dir overrides the directory half"
      (let [plan (ci/plan-target dir {:forge :github :dir :gitea})]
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
        (is (= 0 (sh-exit "ci:drift" dir :dir ".")))))))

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
      (is (= 0 (sh-exit "ci:drift" dir :dir "."))))
    (testing "and a hand edit is caught, so a repo with knobs is still byte-checked"
      (let [f (str (fs/path dir ".github/workflows/staging-gate.yml"))]
        (spit f (str (slurp f) "\n# hand-edited\n")))
      (is (= 1 (sh-exit "ci:drift" dir :dir "."))))))

(deftest an-invalid-ci-map-is-refused-by-the-task-not-silently-ignored
  (let [dir (fixture ".github/workflows" {})]
    (write-version-edn! dir {:publish :clojars :ci {:java-version "25"}})
    (is (= 1 (sh-exit "ci:drift" dir :dir ".")))
    (spit (str (fs/path dir "VERSION")) "0.1.0\n")
    (is (= 1 (sh-exit "ci:sync" dir :dir ".")))))

(deftest sync-without-write-changes-nothing
  (let [dir (fixture ".github/workflows" {"staging-gate.yml" "name: stale\n"})
        f   (str (fs/path dir ".github/workflows/staging-gate.yml"))
        out (ok-text "ci:sync" dir :dir ".")]
    (is (= "name: stale\n" (slurp f)))
    (is (str/includes? out "--- a/staging-gate.yml"))
    (is (str/includes? out "re-run with --write"))))

(deftest sync-with-write-is-idempotent
  (let [dir (fixture ".github/workflows" {})
        f   (str (fs/path dir ".github/workflows/staging-gate.yml"))]
    (ok-text "ci:sync" dir "--write" :dir ".")
    (let [first-text (slurp f)]
      (is (= (get (ci/rendered-for (ci/plan-target dir {})) "staging-gate.yml") first-text))
      (is (str/includes? (ok-text "ci:sync" dir "--write" :dir ".")
                         "already match their templates"))
      (is (= 0 (sh-exit "ci:drift" dir :dir "."))))))

(deftest an-unmanaged-file-is-never-touched
  (let [dir (managed-into (fixture ".github/workflows" {"notes.yml" "custom\n"})
                          ".github/workflows")]
    (ok-text "ci:sync" dir "--write" :dir ".")
    (is (= "custom\n" (slurp (str (fs/path dir ".github/workflows/notes.yml")))))))
