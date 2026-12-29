;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file e pl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

(ns 
  ^{:author "Rich Hickey",
    :doc "This namespace defines Java MethodHandle helper functions for
  Clojure. It is currently alpha and subject to change. Feedback
  welcome"}
  clojure.java.method-handles
  (:refer-clojure :exclude [identity constantly boolean comp push pop])
  (:require clojure.string)
  (:import
   [java.lang.invoke MethodHandles MethodHandle MethodType]
   [clojure.lang RT IFn]))

(set! *warn-on-reflection* true)

(defn instance-of
  "Given some class c, returns a predicative MH that tests if its single arg isA c"
  {:added "1.13"}
  ^MethodHandle [c]
  (-> (.findVirtual (MethodHandles/publicLookup) Class "isInstance"
                    (MethodType/methodType Boolean/TYPE Object))
      (.bindTo c)))

(defn identical-to
  "Given some object x, returns a predicative MH that tests if its single arg is x"
  {:added "1.13"}
  ^MethodHandle [x]
  (-> (.findStatic (MethodHandles/publicLookup) clojure.lang.Util "identical"
                   (MethodType/methodType Boolean/TYPE [Object Object]))
      (.bindTo x)))

(def
 ^{:doc "a MH that performs a Clojure truthiness test on its arg and returns boolean"
   :added "1.13"
   :tag MethodHandle}
 boolean (.findStatic (MethodHandles/publicLookup) RT "booleanCast"
                      (MethodType/methodType Boolean/TYPE Object)))

(def
 ^{:doc "a MH that returns its arg as Object"
   :added "1.13"
   :tag MethodHandle}
 identity (MethodHandles/identity Object))

(defn constantly
  "returns a MH that takes a single arg and returns x"
  {:added "1.13"}
  ^MethodHandle [x]
  (MethodHandles/dropArguments
   (MethodHandles/constant Object x)
   0 [Object]))

(defn on-pred
  "Given some pred fn and an arity (defaults to 1 if not provided),
 returns a predicative (boolean-returning) MH that tests if its args
 satisfy pred, with ordinary Clojure truthiness treatment of the pred
 return value"
  {:added "1.13"}
  (^MethodHandle [pred] (on-pred 1))
  (^MethodHandle [pred arity]
   (-> (MethodHandles/publicLookup)
       (.findVirtual IFn "invoke" (MethodType/genericMethodType arity))
       (MethodHandles/filterReturnValue boolean)
       (.bindTo pred))))

(defn on-fn
  "Given a fn f and an arity (defaults to 1 id not provided), returns
 a MH that invokes that arity of f"
  {:added "1.13"}
  (^MethodHandle [f] (on-fn f 1))
  (^MethodHandle [f arity]
   (-> (MethodHandles/publicLookup)
       (.findVirtual IFn "invoke" (MethodType/genericMethodType arity))
       (.bindTo f))))

(defn on-virtual
  "Returns a MH for a given some class c, virtual method name and arity. The
  method must take and return Object(s)"
  [c method arity]
  (-> (MethodHandles/publicLookup)
      (.findVirtual c method (MethodType/genericMethodType arity))
      (MethodHandles/explicitCastArguments (MethodType/genericMethodType (inc arity)))))

(defn on-static
  "Returns a MH for a given some class c, static method name and arity. The
  method must take and return Object(s)"
  [c method arity]
  (-> (MethodHandles/publicLookup)
      (.findStatic c method (MethodType/genericMethodType arity))))

(defn if-args
  "Given pred-mh accepting a leading subsequence of the args to
 then-mh and returning boolean, and 'then' and 'else' MHs, returns a
 MH with the signature of then-mh that invokes then-mh if pred-mh is
 true for those args, else invokes else-mh. See 'on-pred' which can
 produce a suitable MH given a truthy-returning Clojure pred fn"
  {:added "1.13"}
  ^MethodHandle [pred-mh then-mh else-mh]
  (MethodHandles/guardWithTest pred-mh then-mh else-mh))

(defn comp
  "Takes a set of MHs and returns a MH that is the composition of
  those.  The returned MH takes the number of args of the rightmost
  MH, applies the rightmost of MHs to the args, the next
  MH (right-to-left) to the result, etc."
  {:added "1.13"}
  (^MethodHandle [] identity)
  (^MethodHandle [mhf] mhf)
  (^MethodHandle [mhf mhg] (MethodHandles/filterReturnValue mhg mhf))
  (^MethodHandle [mhf mhg & mhs] (reduce comp (list* mhf mhg mhs))))

(defn bind-first
  "Given a MH and a value v, binds the first arg of MH to v and
  returns a MH of one fewer args"
  {:added "1.13"}
  ^MethodHandle
  [^MethodHandle mh v] (.bindTo mh v))

(defn bind-at
  "Given a MH, a (zero-based) position, and a collection of one or
  more values vs, binds the corresponding args of MH to vs and returns
  a MH of commensurately fewer args"
  {:added "1.13"}
  ^MethodHandle
  [mh pos vs]
  (MethodHandles/insertArguments mh pos (to-array vs)))

(defn push
  "Given some target MH taking (first & rest*) args, and a combining MH
  taking a leading subsequence of rest* args, returns a MH taking
  rest* args and invoking the target with the combiner's result
  prepended. The type of the combiner return must match the type of
  first"
  {:added "1.13"}
  ^MethodHandle [target combiner]
  (MethodHandles/foldArguments target combiner))

(defn pop
  "Given a target MH and some non-negative integer n (default 1),
  returns a MH taking n additonal leading Object args, which are
  discarded before invoking target."
  {:added "1.13"}
  (^MethodHandle [target] (pop target 1))
  (^MethodHandle [target n]
   (if (zero? n)
     target
     (MethodHandles/dropArguments ^MethodHandle target 0 ^java.util.List (repeat n Object)))))
