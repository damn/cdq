LIB="$(pwd)/native/macosx"
clojure -J-Djava.library.path="$LIB" \
        -J-Dorg.lwjgl.librarypath="$LIB" \
        -M:run -m cdq.core
