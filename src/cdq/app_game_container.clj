(ns cdq.app-game-container
  (:import (org.newdawn.slick AppGameContainer)))

(defn create [game width height fullscreen?]
  (AppGameContainer. game width height fullscreen?))
