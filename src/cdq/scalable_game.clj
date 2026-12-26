(ns cdq.scalable-game
  (:import (org.newdawn.slick ScalableGame)))

(defn create [game normal-width normal-height maintain-aspect?]
  (ScalableGame. game normal-width normal-height maintain-aspect?))
