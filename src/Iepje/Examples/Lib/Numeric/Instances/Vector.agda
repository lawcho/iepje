
-- Instances for vectors

module Iepje.Examples.Lib.Numeric.Instances.Vector where

open import Iepje.Examples.Lib.Numeric.Types
open import Iepje.Examples.Lib.Numeric.Classes
open import Iepje.Examples.Lib.Numeric.Instances.Applicative
open import Iepje.Examples.Lib.Numeric.Instances.Fin

open import Agda.Builtin.Nat as Nat using (Nat; zero; suc)
open import Agda.Builtin.Equality
open import Agda.Builtin.Bool
open import Iepje.Internal.Utils using (_&&_)

module VecOps where

  replicate : ∀{n A} → A → Vec A n
  replicate {n = zero} a = []
  replicate {n = suc n} a = a ∷ replicate a
  {-# COMPILE JS replicate = n => _ => x => Array(Number(n)).fill(x) #-}

  zip : ∀{n A B} → Vec (A → B) n → Vec A n → Vec B n
  zip [] [] = []
  zip (f ∷ fs) (a ∷ as) = f a ∷ zip fs as
  {-# COMPILE JS zip = _ => _ => _ => arr1 => arr2 => arr1.map((f,i) => f(arr2[i])) #-}

  foldl : ∀{n}{A B : Set} → A → (A → B → A) → Vec B n → A
  foldl acc f [] = acc
  foldl acc f (x ∷ v) = foldl (f acc x) f v
  {-# COMPILE JS foldl = _ => _ => _ => acc0 => f => arr => arr.reduce((acc,x) => f(acc)(x), acc0) #-}

  sum : ∀{n A B} → {{_ : Has-+ B A B}} {{_ : Has-0 B}} → Vec A n → B
  sum = foldl get-0 _+_

module Conversion where

  tabulate : ∀{n A} → (Fin n → A) → Vec A n
  tabulate {zero} f = []
  tabulate {suc n} f = f zero ∷ tabulate λ m → f (suc m)
  {-# COMPILE JS tabulate = n => _ => f => [...Array(Number(n))].map((_,i) => f(BigInt(i))) #-}

  lookup : ∀{n A} → Vec A n → Fin n → A
  lookup (x ∷ _) zero = x
  lookup (_ ∷ v) (suc m) = lookup v m
  {-# COMPILE JS lookup = _ => _ => arr => i => arr[i] #-}

instance
  hpure-Vec : ∀{n A} → Has-pure A (Vec A n)
  hpure-Vec = mk-pure VecOps.replicate

  h<*>-Vec : ∀{n A B} → Has-<*> (Vec (A → B) n) (Vec A n) (Vec B n)
  h<*>-Vec = mk-<*> VecOps.zip

  h0-Vec : ∀{n A} → {{_ : Has-0 A}} → Has-0 (Vec A n)
  h0-Vec = mk-0 (VecOps.replicate get-0)

  h*-Vec-l : ∀{n A B C} → {{_ : Has-* A B C}} → Has-* A (Vec B n) (Vec C n)
  h*-Vec-l = mk-* λ a vb → pure (a *_) <*> vb

  h*-Vec-r : ∀{n A B C} → {{_ : Has-* A B C}} → Has-* (Vec A n) B (Vec C n)
  h*-Vec-r = mk-* λ va b → pure (_* b) <*> va

module Vec-Applicative-Instances {n} = Applicative-Instances (λ A → Vec A n)
