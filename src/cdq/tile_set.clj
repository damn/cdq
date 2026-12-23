(ns cdq.tile-set
  (:import (org.newdawn.slick.tiled TileSet)))

(defn first-gid [tile-set]
  (.firstGID ^TileSet tile-set))

(defn tiles-across [tile-set]
  (.tilesAcross ^TileSet tile-set))
