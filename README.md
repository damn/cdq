# cdq
Action Video Game written in Clojure

# How to start

Required libraries: java, clojure

compile Slick (from the slick checkout) and the game's Java sources
```
clojure -X:deps prep
mkdir -p target/classes
javac -encoding UTF-8 -cp "$(clojure -Spath)" -d target/classes \
  $(find src -name '*.java')
```

start the game
```
./g
```

```
lein run -m dev-loop cdq.core/game!
lein run -m mapgen.test
lein run -m game.tools.tiletransition-combinations-renderer
lein run -m game.tools.neighbourvalues.greenwalls
```

in order to start.

Make sure you have the correct native libraries set up in project.clj (osx, windows or linux).


__This project was a learning experience for me in 2010, this is not idiomatic clojure__



<img src="screenshot.png">

Videos:

* https://www.youtube.com/watch?v=gVRvadHqaT8
* https://www.youtube.com/watch?v=71WBZr9RqDo
