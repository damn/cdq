(ns dev-loop
  (:require [clj-commons.pretty.repl :as pretty-repl]
            [clojure.java.io :as io]
            [clojure.tools.namespace.repl]
            [nrepl.server]))

(comment
  (restart!)
  )

(clojure.tools.namespace.repl/disable-reload!) ; keep same connection/nrepl-server up throughout refreshs

(def ^Object obj (Object.))

(def thrown (atom false))

(defn handle-throwable! [t]
  (binding [*print-level* 3]
    (pretty-repl/pretty-pst t 24))
  (reset! thrown t))

(defn restart!
  []
  (if @thrown
    (do
     (reset! thrown false)
     (locking obj
       (println "\n\n>>> RESTARTING <<<")
       (.notify obj)))
    (println "\n Application still running! Cannot restart.")))

(declare refresh-error)

(declare start-app-entry start-app-args)

(defn- invoke-main!
  []
  (let [sym (symbol start-app-entry)
        f (requiring-resolve sym)]
    (when-not f
      (throw (ex-info (str "Cannot resolve main " sym)
                      {:sym sym :entry start-app-entry})))
    (apply f start-app-args)))

(defn start-dev-loop!
  []
  (try (invoke-main!)
       (catch Throwable t
         (handle-throwable! t)))
  (loop []
    (when-not @thrown
      (.bindRoot #'refresh-error (clojure.tools.namespace.repl/refresh :after 'dev-loop/start-dev-loop!))
      (handle-throwable! refresh-error))
    (locking obj
      (Thread/sleep 10)
      (println "\n\n>>> WAITING FOR RESTART <<<")
      (.wait obj))
    (recur)))

(defn save-port-file!
  "Writes `.nrepl-port` so clients can infer the nREPL server port."
  [server]
  (let [port (:port server)
        port-file (io/file ".nrepl-port")]
    (.deleteOnExit ^java.io.File port-file)
    (spit port-file port)))

(declare nrepl-server)

(defn -main
  [entry & args]
  (when-not entry
    (binding [*out* *err*]
      (println "Usage: lein run -m dev-loop <ns-or-var> [main-args...]"))
    (System/exit 1))
  (.bindRoot #'start-app-entry entry)
  (.bindRoot #'start-app-args (vec args))
  (.bindRoot #'nrepl-server (nrepl.server/start-server))
  (save-port-file! nrepl-server)
  (println "Started nrepl server on port" (:port nrepl-server))
  (start-dev-loop!))
