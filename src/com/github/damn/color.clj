(ns com.github.damn.color
  (:import (org.newdawn.slick Color)))

(def transparent Color/transparent)
(def white       Color/white)
(def yellow      Color/yellow)
(def red         Color/red)
(def blue        Color/blue)
(def green       Color/green)
(def black       Color/black)
(def gray        Color/gray)
(def cyan        Color/cyan)
(def dark-gray   Color/darkGray)
(def light-gray  Color/lightGray)
(def pink        Color/pink)
(def orange      Color/orange)
(def magenta     Color/magenta)

(defn color? [x]
  (instance? Color x))

(defn ->Color 
  [color]
  (cond (vector? color)
        (let [[r g b a] color]
          (Color. (float r) 
                  (float g) 
                  (float b) 
                  (float a)))
        (color? color)
        color
        :else
        (assert false)))

(defn darker [color n]
  (Color/.darker color n))

(defn brighter [color n]
  (Color/.brighter color n))

(defn scale-copy [color scl]
  (.scaleCopy ^Color color scl))

(defn r [c] (.r ^Color c))
(defn g [c] (.g ^Color c))
(defn b [c] (.b ^Color c))
