# Clojure CLI

https://ports.macports.org/port/clojure/

```
sudo port install clojure

# resolve libraries and print the classpath
clojure -Spath

# compile Slick (from the slick checkout) and the game's Java sources
clojure -X:deps prep
mkdir -p target/classes
javac -encoding UTF-8 -cp "$(clojure -Spath)" -d target/classes \
  $(find src -name '*.java')

# Start the game
./g
```
