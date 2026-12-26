(ns cdq.basic-game
  (:import (org.newdawn.slick BasicGame)))

(defn create 
  [{:keys [title init update render]}]
  (proxy [BasicGame] [title]
    (init [container]
      (init container))
    (update [container delta]
      (update container delta))
    (render [container g]
      (render container g))))
