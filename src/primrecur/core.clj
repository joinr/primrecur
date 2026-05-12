(ns primrecur.core
  (:require [primrecur.patch]
            [clojure.tools.macro :as macro]
            [jise.utils :as ju]
            [clj-java-decompiler.core :as dc]))


(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

;;This makes us sad!  Despite having  primitive fn path,
;;we end up seeing the recursive call site for fibonacci doing some stuff
;;that is NOT invokePrim!

(dc/decompile
 (fn  fibonnaci  ^long [^long n]
   (if (<= n 1)
     n
     (+
      (fibonnaci (- n 1))
      (fibonnaci (- n 2))))))

;; public final class core$fibonnaci__13000 extends AFunction implements LL
;; {
;;     @Override
;;     public final long invokePrim(final long n) {
;;         Number n2;
;;         if (n <= 1L) {
;;             n2 = Numbers.num(n);
;;         }
;;         else {
;;             final Object invoke = this.invoke(Numbers.num(Numbers.minus(n, 1L)));
;;             final Object invoke2 = this.invoke(Numbers.num(Numbers.minus(n, 2L)));
;;             this = null;
;;             n2 = Numbers.add(invoke, invoke2);
;;         }
;;         return n2.longValue();
;;     }

;;     @Override
;;     public Object invoke(final Object o) {
;;         return ((IFn.LL)this).invokePrim(RT.longCast(o));
;;     }
;; }


;;We see it traverses the invoke path on self-recursion, despite hinting!
;;So we get boxed math, blech.

;;If we're explicit, primitive recursion is possible:

(dc/decompile
 (fn  fibonnaci  ^long [^long n]
   (if (<= n 1)
     n
     (+
      (.invokePrim ^clojure.lang.IFn$LL fibonnaci (- n 1))
      (.invokePrim ^clojure.lang.IFn$LL fibonnaci (- n 2))))))

;; public final class core$fibonnaci__13030 extends AFunction implements LL
;; {
;;     @Override
;;     public final long invokePrim(final long n) {
;;         return (n <= 1L) ? n : (((IFn.LL)this).invokePrim(n - 1L) + ((IFn.LL)this).invokePrim(n - 2L));
;;     }

;;     @Override
;;     public Object invoke(final Object o) {
;;         return ((IFn.LL)this).invokePrim(RT.uncheckedLongCast(o));
;;     }

;;Much better.  We see a complete absense of boxed math (no clojure.Numbers), and we just have inline long arithmetic.  Yet this invocation is ugly!

;;We really want a smarter compiler that can identify primitive named recursion and emit invokPrim for us all along....

(dc/decompile
 (fn fib ^long [^long n]
   (macro/macrolet!
    [(fib [& body]
          (let [fb (with-meta 'fib {:tag 'clojure.lang.IFn$LL})]
            `(.invokePrim ~fb  ~@body)))]
    (if (<= n 1)
      n
      (+
       (fib (- n 1))
       (fib (- n 2)))))))

;; public final class core$fib__13128 extends AFunction implements LL
;; {
;;     @Override
;;     public final long invokePrim(final long n) {
;;         return (n <= 1L) ? n : (((IFn.LL)this).invokePrim(n - 1L) + ((IFn.LL)this).invokePrim(n - 2L));
;;     }

;;     @Override
;;     public Object invoke(final Object o) {
;;         return ((IFn.LL)this).invokePrim(RT.uncheckedLongCast(o));
;;     }
;; }

;;Can we get there without having to write stuff manually?

;;We could write some additional macrology to get here, but I was already
;;messing with another approach using JISE for a different problem.  It
;;provides custom bytecode emission via a light java edsl in clojure,
;;so you get write java without writing java.  You also get to emit
;;much more refined bytecode than the clojure compiler might prescribe...

;;JISE offers some convenience wrappers that let us define classes
;;that implement IFn and various invokePrim interfaces, but with
;;tighter interop at the class level through custom bytecode emission.
;;We get a couple of benefits: just refer to 'this' and types are
;;inferred, args are automatically flowed to efficient java ops so
;;we handle longs automatically, and any other value type.

(dc/decompile
 (ju/defn+ fib ^long [^long n]
   (if (<= n 1)
     n
     (+
      (fib (- n 1))
      (fib (- n 2))))))

;; public class fib extends AFunction implements IFn, LL
;; {
;;     @Override
;;     public long invokePrim(final long n) {
;;         if (n <= 1L) {
;;             return n;
;;         }
;;         return this.invokePrim(n - 1L) + this.invokePrim(n - 2L);
;;     }

;;     @Override
;;     public Object invoke(final Object n) {
;;         return ((LL)this).invokePrim((long)n);
;;     }
;; }
