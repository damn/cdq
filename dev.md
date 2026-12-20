# Maven

https://maven.apache.org/install.html

```
sudo port install maven3
sudo port select --set maven maven3
mvn --version
```

# Leiningen

https://codeberg.org/leiningen/leiningen

```
cd leiningen-core
mvn install
mvn dependency:build-classpath -Dmdep.outputFile=cp.txt
cp cp.txt .lein-bootstrap
cd to root of this project
./leiningen/bin/lein version
```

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
