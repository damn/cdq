(defproject cyberdungeonquest "alpha 3-SNAPSHOT"
  :dependencies [[org.clojure/clojure "1.12.0"]
                 [org.lwjgl/lwjgl "3.4.3"]
                 [org.lwjgl/lwjgl "3.4.3" :classifier "natives-macos"]
                 [org.lwjgl/lwjgl-glfw "3.4.3"]
                 [org.lwjgl/lwjgl-glfw "3.4.3" :classifier "natives-macos"]
                 [org.lwjgl/lwjgl-opengl "3.4.3"]
                 [org.lwjgl/lwjgl-opengl "3.4.3" :classifier "natives-macos"]
                 [org.lwjgl/lwjgl-openal "3.4.3"]
                 [org.lwjgl/lwjgl-openal "3.4.3" :classifier "natives-macos"]
                 ;; inlined from com.nothingtofind/slick2d (customized-0.1.0-SNAPSHOT) -> slick/src
                 [org.jcraft/jorbis "0.0.17"]
                 [org.clojars.aseipp/ibxm "0.0.1"]

                 ;dev-loop:
                 [org.clj-commons/pretty "3.2.0"]
                 [org.clojure/tools.namespace "1.3.0"]
                 [nrepl "0.9.0"]
                 ]
  ;; grid2d inlined at src/data/grid2d.clj
  ;; slick2d inlined at slick/src
  ;; LWJGL 2 class names are provided by the shim under src/org/lwjgl
  :java-source-paths ["src" "slick/src"]
  :resource-paths ["resources" "testdata"]
  :aot [cdq.core] ; read-string of Animation record
  :main cdq.core
  :uberjar-name "cdq_3.jar"
  :omit-source true
  :manifest {"Launcher-Main-Class" "cdq.core"
             "SplashScreen-Image" "splash.gif"
             "Launcher-VM-Args" "-Xms256m -Xmx256m"}
  :jvm-opts ~(into ["-Xms256m"
                    "-Xmx256m"
                    "-Dvisualvm.display.name=CDQ"]
                   (when (re-find #"(?i)mac" (System/getProperty "os.name" ""))
                     ["-XstartOnFirstThread"]))
  :profiles {:uberjar {:aot [game.starter cdq.core]
                       :main game.starter}}
  :plugins [[lein-hiera "2.0.0"]]
  :aliases {"build" ["do" "clean" "uberjar"]}
  :global-vars {*warn-on-reflection* true
                *print-level* 3}
  )

; TODO
; * seeking slowdown missle shoots even if no line of sight to player
; * check spells ignore armor?
; * nova should need line of sight to damage?
