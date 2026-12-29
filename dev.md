# Clojure CLI

https://ports.macports.org/port/clojure/

```
sudo port install clojure

# resolve libraries and print the classpath
clojure -Spath

# compile Slick and the game's Java sources
mkdir -p target/classes
javac -encoding UTF-8 -cp "$(clojure -Spath)" -d target/classes \
  $(find src slick/src -name '*.java' ! -path '*/tests/*')

# Start the game
./g
```
