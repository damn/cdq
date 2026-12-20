(ns com.github.damn.vector2f
  (:import (org.newdawn.slick.geom Vector2f)))

(defn x [^Vector2f v]
  (.x v))

(defn y [^Vector2f v]
  (.y v))

(defn ->Vector2f [x y]
  (Vector2f. x y))

(defn scale [v n]
  (Vector2f/.scale v n))

(defn normalise [v]     
  (Vector2f/.normalise v))

(defn add [v1 v2] 
  (Vector2f/.add v1 ^Vector2f v2))

(defn length [v]     
  (Vector2f/.length v))

(defn distance [v1 v2]
  (Vector2f/.distance v1 v2))

(defn theta [v]
  (Vector2f/.getTheta v))

(defn sub [v1 v2]
  (Vector2f/.sub v1 v2))
