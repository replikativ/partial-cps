(ns is.simm.partial-cps.compiler-macro)

(defmacro twice
  "A compiler macro, as ClojureScript's `get-in` is in Clojurific: a literal
   folds at compile time, any other argument leaves the call to the function
   `twice`, by returning `&form`."
  [x]
  (if (number? x) (* 2 x) &form))
