(ns dev)

(comment

  (require '[clojure.java.io :as io])

  (def root (io/file "."))
  (def fs (file-seq root))
  (println "Found " (count fs) "files ")
  ; 1427 files

  (map java.io.File/.getPath (take 10 fs))
  ("." "./smoke" "./game_system_java" "./project.clj" "./LICENSE.md" "./wav" "./wav/bfxr_armorhit.wav" "./wav/bfxr_coinget.wav" "./wav/fanfare10.wav" "./wav/bfxr_bossdeath.wav")

  (require '[clojure.string :as str])
  (defn path-segments [file]
    (str/split (java.io.File/.getPath file) #"/"))

  (map path-segments (take 10 fs))
  (["."] ["." "smoke"] ["." "game_system_java"] ["." "project.clj"] ["." "LICENSE.md"] ["." "wav"] ["." "wav" "bfxr_armorhit.wav"] ["." "wav" "bfxr_coinget.wav"] ["." "wav" "fanfare10.wav"] ["." "wav" "bfxr_bossdeath.wav"])

  (every? (fn [f]
            (= "." (first (path-segments f))))
          fs)
  true

  (set (map (comp second path-segments) fs))
  #{nil "style_guide.md" "README.md" "mvim" "itch-push-windows.sh" "codox" ".DS_Store" "docs.md" "wav" "file_graph" "src" ".nrepl-port" "longest_forms.clj" ".cpcache" "game_system_java" "package-windows.sh" ".gitignore" "shapedrawer_demo" "target" "ns_graph" "LICENSE.md" "project.clj" "deps.edn" "smoke" ".git" "install-vim.sh" "resources" "test"}

  ; now ignore .cpcache and .git and see how many files - also target?

  (count (remove (fn [file]
                   (#{".cpcache" ".git" "target"} (second (path-segments file))))
                 fs))
  ; 999
  ; from which 520+ are the creature animations!
  ; which already exist on one spritesheet
  ; only I manually set the boundaries!!!
  ; and the whole floating point 2D plane is also messy

  ; I could use creature.png
  ; and use a standardised size for each entity?
  ; and why is it a rectangle? why not a circle?

  ; TODO I DONT EVEN KNOW WHERE TO GREP 
  ; IN THIS PROJECT!!!
  ; it says unused: wav/slash.wav
  ; I dont know which file types we have and how to grep
  ; and if I know maybe i should assert it somehow (run assertion on file buildup)

  (require '[clojure.pprint :refer [pprint]])
  (spit "foobar"
        (with-out-str
          (pprint
            (map java.io.File/.getPath
                 (remove (fn [file]
                           (#{".cpcache" ".git" ".target"} (second (path-segments file))))
                         fs)))))
  
  
  )
