
module Iepje.Examples.Lib.Numeric.Types where

open import Agda.Builtin.Nat
open import Agda.Builtin.Int
open import Agda.Builtin.Float
open import Agda.Builtin.Equality
open import Agda.Builtin.List
open import Agda.Builtin.Bool

ℕ = Nat
ℤ = Int
𝔽 = Float

record _² (A : Set) : Set where
  constructor _,_
  field x : A
  field y : A

data Vec (A : Set) : Nat → Set where
  [] : Vec A 0
  _∷_ : ∀{n} → A → Vec A n → Vec A (suc n)

{-# COMPILE JS Vec.[] = [] #-}
{-# COMPILE JS Vec._∷_ = _ => x => arr => [x].concat(arr)  #-}
{-# COMPILE JS Vec = ((arr,v) => 0 < arr.length ? v["_∷_"](arr.length - 1, arr[0],arr.slice(1)) : v["[]"]()) #-}

data Fin : Nat → Set where
  zero : ∀{@0 n} → Fin (suc n)
  suc : ∀{@0 n} → Fin n → Fin (suc n)

{-# COMPILE JS Fin.zero = _ => 0n #-}
{-# COMPILE JS Fin.suc = _ => x => 1n + x #-}
{-# COMPILE JS Fin = ((x,v) => 0n < x ? v["suc"](null, x-1n) : v["zero"](null) ) #-}
