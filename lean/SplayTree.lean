-- Splay Tree: a self-adjusting binary search tree.
-- Each access splays the target node to the root using zig/zig-zig/zig-zag rotations,
-- giving amortized O(log n) operations.

inductive SplayTree (α : Type) where
  | nil  : SplayTree α
  | node : α → SplayTree α → SplayTree α → SplayTree α
  deriving Repr

namespace SplayTree

-- Right rotation: left child becomes new root
--      x              y
--     / \            / \
--    y   C    →     A   x
--   / \                / \
--  A   B              B   C
private def rotR : SplayTree α → SplayTree α
  | node x (node y a b) c => node y a (node x b c)
  | t => t

-- Left rotation: right child becomes new root
--    x                y
--   / \              / \
--  A   y    →       x   C
--     / \          / \
--    B   C        A   B
private def rotL : SplayTree α → SplayTree α
  | node x a (node y b c) => node y (node x a b) c
  | t => t

/-- Splay: move the node with key closest to `k` to the root.
    If `k` is present it will be at the root; otherwise the last
    visited node (the would-be parent) will be at the root. -/
def splay [Ord α] (k : α) : SplayTree α → SplayTree α
  | nil => nil
  | t@(node x l r) =>
    match compare k x with
    | .eq => t
    | .lt =>
      match l with
      | nil => t                          -- k not found, x is closest
      | node y ll lr =>
        match compare k y with
        | .eq => rotR t                   -- zig: target is left child
        | .lt =>                          -- zig-zig: target in left-left
          let ll' := splay k ll
          rotR (rotR (node x (node y ll' lr) r))
        | .gt =>                          -- zig-zag: target in left-right
          let lr' := splay k lr
          rotR (node x (rotL (node y ll lr')) r)
    | .gt =>
      match r with
      | nil => t                          -- k not found, x is closest
      | node y rl rr =>
        match compare k y with
        | .eq => rotL t                   -- zig: target is right child
        | .gt =>                          -- zig-zig: target in right-right
          let rr' := splay k rr
          rotL (rotL (node x l (node y rl rr')))
        | .lt =>                          -- zig-zag: target in right-left
          let rl' := splay k rl
          rotL (node x l (rotR (node y rl' rr)))

/-- Splay the maximum element to the root of a non-empty tree. -/
private def splayMax : SplayTree α → SplayTree α
  | nil => nil
  | t@(node _ _ nil) => t               -- already at root
  | node x l (node y rl nil) =>         -- zig
    rotL (node x l (node y rl nil))
  | node x l (node y rl rr) =>          -- zig-zig
    let rr' := splayMax rr
    rotL (rotL (node x l (node y rl rr')))

/-- Insert `k` into the tree. If already present, replaces the value. -/
def insert [Ord α] (k : α) : SplayTree α → SplayTree α
  | nil => node k nil nil
  | t =>
    match splay k t with
    | nil => node k nil nil
    | node x l r =>
      match compare k x with
      | .eq => node k l r               -- key already present
      | .lt => node k l (node x nil r)  -- split: k < x, x goes right
      | .gt => node k (node x l nil) r  -- split: k > x, x goes left

/-- Test membership.  Returns `(found, splayed-tree)` so callers can
    reuse the rebalanced tree. -/
def contains [Ord α] (k : α) (t : SplayTree α) : Bool × SplayTree α :=
  let t' := splay k t
  match t' with
  | nil        => (false, nil)
  | node x _ _ => (compare k x == .eq, t')

/-- Delete `k` from the tree.  No-op if absent. -/
def delete [Ord α] (k : α) (t : SplayTree α) : SplayTree α :=
  match splay k t with
  | nil => nil
  | node x l r =>
    if compare k x != .eq then
      node x l r          -- k not present
    else
      match l with
      | nil => r          -- no left subtree: right subtree is the result
      | _   =>
        -- Splay the max of the left subtree to its root; it will have
        -- no right child, so we can attach r there directly.
        match splayMax l with
        | nil         => r
        | node m ml _ => node m ml r

/-- In-order (sorted) traversal. -/
def toList : SplayTree α → List α
  | nil        => []
  | node x l r => toList l ++ [x] ++ toList r

/-- Build a tree from a list. -/
def fromList [Ord α] (xs : List α) : SplayTree α :=
  xs.foldl (fun t x => insert x t) nil

/-- Number of elements. -/
def size : SplayTree α → Nat
  | nil        => 0
  | node _ l r => 1 + size l + size r

end SplayTree

-- ---------------------------------------------------------------------------
-- Quick smoke-test with #eval
-- ---------------------------------------------------------------------------

section Demo

open SplayTree

private def t0 : SplayTree Nat := fromList [5, 3, 7, 1, 4, 6, 8, 2]

#eval t0.toList        -- [1, 2, 3, 4, 5, 6, 7, 8]
#eval t0.size          -- 8

-- Insert a duplicate and a new value
private def t1 := t0 |> insert 5 |> insert 9
#eval t1.toList        -- [1, 2, 3, 4, 5, 6, 7, 8, 9]
#eval t1.size          -- 9

-- Membership checks
#eval (t1.contains 7).1   -- true
#eval (t1.contains 10).1  -- false

-- Delete existing and absent keys
private def t2 := t1 |> delete 5 |> delete 99
#eval t2.toList        -- [1, 2, 3, 4, 6, 7, 8, 9]
#eval t2.size          -- 8

end Demo
