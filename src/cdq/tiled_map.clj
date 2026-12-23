(ns cdq.tiled-map
  (:import (org.newdawn.slick.tiled TiledMap)))

(defn tile-id [tiled-map x y layer-idx]
  (TiledMap/.getTileId tiled-map x y layer-idx))

(defn tile-set-by-gid [tiled-map gid]
  (TiledMap/.getTileSetByGID tiled-map gid))
