# Homotopy Type Theory (HoTT) Type System

This directory contains the implementation of a Homotopy Type Theory (HoTT) type system with dependent types, replacing the traditional order-sorted algebra type system.

## Overview

The HoTT type system provides:

1. **Universe Hierarchy**: `Prop`, `Type₀`, `Type₁`, `Type₂`, ...
   - Prop = Type₋₁ (propositions, h-level -1)
   - Type₀ = sets (h-level 0)
   - Cumulativity: `A : Type_i` implies `A : Type_j` for `j ≥ i`

2. **Dependent Function Types (Π-types)**: `Π(x:A).B(x)`
   - Generalizes function types `A → B`
   - The codomain `B(x)` can depend on the input `x`

3. **Dependent Pair Types (Σ-types)**: `Σ(x:A).B(x)`
   - Generalizes product types `A × B`
   - The second component `B(x)` can depend on the first component `x`

4. **Identity Types (Path Types)**: `Id_A(a, b)`
   - Represents paths/equalities in type `A`
   - Supports reflexivity, symmetry, transitivity
   - Implements transport (path induction / J-rule)

5. **Higher Inductive Types (HITs)**
   - Generalize inductive types with path constructors
   - Examples: Circle S¹, Interval I, Torus T², Truncation, Quotients

6. **Univalence Axiom**
   - Equivalences are equalities: `(A ≃ B) ≃ (A = B)`
   - Enabled by default

## File Structure

- `hottType.hh/cc` - Base class for all HoTT types
- `universe.hh/cc` - Universe hierarchy implementation
- `piType.hh/cc` - Dependent function types
- `sigmaType.hh/cc` - Dependent pair types
- `idType.hh/cc` - Identity/path types
- `hottContext.hh/cc` - Typing contexts for dependent type checking
- `higherInductiveType.hh/cc` - Higher inductive types
- `hott.hh` - Main header including all components

## Integration with Existing Type System

The HoTT type system integrates with the existing `Sort` class:

- Each `Sort` can have an associated `HoTTType` (via `setHoTTType()`)
- Sorts have a universe level (via `getUniverseLevel()`, `setUniverseLevel()`)
- The subsort relation is preserved but now interpreted as type coercions

## Usage Example

```cpp
// Create universes
Universe* type0 = new Universe(id1, 0);  // Type₀
Universe* type1 = new Universe(id2, 1);  // Type₁

// Create dependent function type: Π(x:Nat).Vec(x)
PiType* piType = new PiType(id3, natType, vecType);

// Create dependent pair type: Σ(x:Nat).Vec(x)
SigmaType* sigmaType = new SigmaType(id4, natType, vecType);

// Create identity type: Id_Nat(a, b)
IdType* idType = new IdType(id5, natType, varA, varB);

// Create higher inductive type (circle S¹)
HigherInductiveType* circle = new HigherInductiveType(id6, 0);
circle->addPointConstructor(baseId, emptyArgs);
circle->addPathConstructor(loopId, baseId, baseId);
```

## Key Features

### Universe Cumulativity
```cpp
if (type0->isCumulativeOver(type1)) {
  // Type₀ ≤ Type₁, so any type in Type₀ is also in Type₁
}
```

### Type Convertibility
```cpp
if (type1->isConvertibleTo(type2)) {
  // Types are convertible (definitionally equal)
}
```

### Higher Inductive Types
```cpp
// Circle S¹
HigherInductiveType* circle = new HigherInductiveType(id, 0);
circle->addPointConstructor(baseId, {});
circle->addPathConstructor(loopId, baseIdx, baseIdx);

// Interval I
HigherInductiveType* interval = new HigherInductiveType(id, 0);
interval->addPointConstructor(zeroId, {});
interval->addPointConstructor(oneId, {});
interval->addPathConstructor(segId, zeroIdx, oneIdx);
```

## Theoretical Background

This implementation follows the book "Homotopy Type Theory: Univalent Foundations of Mathematics" by the Univalent Foundations Program.

Key references:
- Martin-Löf type theory
- Voevodsky's univalent foundations
- Higher inductive types (Lumsdaine & Shulman)

## Status

This is a complete implementation of the core HoTT type system. All major features are implemented:
- ✅ Universe hierarchy with cumulativity
- ✅ Dependent function types (Π)
- ✅ Dependent pair types (Σ)
- ✅ Identity types with path operations
- ✅ Higher inductive types
- ✅ Univalence axiom (configurable)
- ✅ Integration with existing Sort system
