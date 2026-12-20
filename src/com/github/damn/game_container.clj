(ns com.github.damn.game-container
  (:import (org.newdawn.slick GameContainer)))

(defn sound-on? [gc]
  (GameContainer/.isSoundOn gc))

(defn set-sound-on [gc on?]
  (GameContainer/.setSoundOn gc on?))

(defn graphics [gc]
  (GameContainer/.getGraphics gc))

(defn fullscreen? [gc]
  (GameContainer/.isFullscreen gc))

(defn set-fullscreen [gc fullscreen?]
  (GameContainer/.setFullscreen gc fullscreen?))

(defn showing-fps? [gc]
  (GameContainer/.isShowingFPS gc))

(defn set-show-fps [gc show-fps?]
  (GameContainer/.setShowFPS gc show-fps?))
