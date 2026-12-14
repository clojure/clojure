;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

(ns 
  ^{:author "Rich Hickey",
    :doc "This file defines Java MethodHandle functions for Clojure."}
  clojure.java.method-handles
  (:refer-clojure :exclude [identity constantly boolean comp])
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
 "Given some pred fn, returns a predicative MH that tests
 if its single arg satisfies pred, with ordinary Clojure truthiness
 treatment of the return value"
 {:added "1.13"}
 ^MethodHandle
 [pred]
 (-> (MethodHandles/publicLookup)
     (.findVirtual IFn "invoke" (MethodType/genericMethodType 1))
     (MethodHandles/filterReturnValue boolean)
     (.bindTo pred)))

(defn on-fn
 "Given an arity and a fn f, returns a MH that invokes that arity of f"
 {:added "1.13"}
 ^MethodHandle
 [arity f]
 (-> (MethodHandles/publicLookup)
     (.findVirtual IFn "invoke" (MethodType/genericMethodType arity))
     (.bindTo f)))

(defn if-first-arg
  "Given pred, then and else MHs, returns a MH with the signature of
 then-mh that invokes then-mh if pred-mh is true for the first arg,
 else invokes else-mh"
  {:added "1.13"}
  ^MethodHandle
  [pred-mh then-mh else-mh]
  (-> pred-mh
      (MethodHandles/dropArgumentsToMatch
       0 (.parameterList (MethodHandle/.type then-mh)) 0)
      (MethodHandles/guardWithTest then-mh else-mh)))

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