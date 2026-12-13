module Test.Main where

import Prelude

import Data.Eq (class Eq1)
import Data.Foldable (class Foldable, all, foldMap, foldl, foldr, length, sum)
import Data.Maybe (Maybe(..), maybe)
import Data.Semigroup.Foldable (class Foldable1, foldl1Default, foldr1Default)
import Data.Semigroup.Traversable (class Traversable1, sequence1Default)
import Data.Traversable (class Traversable, sequenceDefault, traverse)
import Data.Tuple (Tuple(..), uncurry)
import Data.Unfoldable as U
import Data.Unfoldable1 as U1
import Effect (Effect)
import Effect.Console (log, logShow)
import Effect.Ref as Ref
import Test.Assert (assert, assertEqual)

data NonEmpty f a = NonEmpty a (f a)

derive instance eqNonEmpty :: (Eq1 f, Eq a) => Eq (NonEmpty f a)

instance showNonEmpty :: (Show a, Show (f a)) => Show (NonEmpty f a) where
  show (NonEmpty a fa) = "(NonEmpty " <> show a <> " " <> show fa <> ")"

instance functorNonEmpty :: Functor f => Functor (NonEmpty f) where
  map f (NonEmpty a fa) = NonEmpty (f a) (map f fa)

instance foldableNonEmpty :: Foldable f => Foldable (NonEmpty f) where
  foldr f z (NonEmpty a fa) = f a (foldr f z fa)
  foldl f z (NonEmpty a fa) = foldl f (f z a) fa
  foldMap f (NonEmpty a fa) = f a <> foldMap f fa

instance foldable1NonEmpty :: Foldable f => Foldable1 (NonEmpty f) where
  foldMap1 f (NonEmpty a fa) = foldl (\acc x -> acc <> f x) (f a) fa
  foldr1 = foldr1Default
  foldl1 = foldl1Default

instance traversableNonEmpty :: Traversable f => Traversable (NonEmpty f) where
  traverse f (NonEmpty a fa) = NonEmpty <$> f a <*> traverse f fa
  sequence = sequenceDefault

instance traversable1NonEmptyArray :: Traversable1 (NonEmpty Array) where
  traverse1 f (NonEmpty a xs) =
    case foldr step Nothing xs of
      Nothing -> (\x -> NonEmpty x []) <$> f a
      Just fxs -> NonEmpty <$> f a <*> fxs
    where
    step x acc =
      Just $ maybe
        ((\y -> [y]) <$> f x)
        (\ys -> (\y rest -> [y] <> rest) <$> f x <*> ys)
        acc
  sequence1 = sequence1Default

instance unfoldable1NonEmpty :: U.Unfoldable f => U1.Unfoldable1 (NonEmpty f) where
  unfoldr1 f = uncurry NonEmpty <<< map (U.unfoldr $ map f) <<< f

type Item = { id :: Int, label :: String }

collatz :: Int -> Array Int
collatz = U.unfoldr step
  where
  step 1 = Nothing
  step n =
    Just $
      Tuple n $
        if n `mod` 2 == 0
        then n / 2
        else n * 3 + 1

nextCounter :: Ref.Ref Int -> Effect Int
nextCounter ref = Ref.modify (_ + 1) ref

main :: Effect Unit
main = do
  let recA = { id: 1, label: "alpha" }
  let recB = { id: 2, label: "beta" }

  log "Collatz 1000"
  logShow $ collatz 1000

  log "Test unfoldr"
  assertEqual { actual: U.unfoldr (\_ -> Nothing :: Maybe (Tuple Int Int)) 0, expected: [] }
  assertEqual { actual: U.unfoldr (\n -> if n <= 0 then Nothing else Just (Tuple n (n - 1))) 4, expected: [4, 3, 2, 1] }
  assertEqual { actual: U.unfoldr (\n -> if n <= 0 then Nothing else Just (Tuple ("s" <> show n) (n - 1))) 3, expected: ["s3", "s2", "s1"] }
  assertEqual
    { actual: U.unfoldr (\n -> if n > 2 then Nothing else Just (Tuple { id: n, label: "item" } (n + 1))) 1
    , expected: [{ id: 1, label: "item" }, { id: 2, label: "item" }]
    }
  let largeUnfoldr = U.unfoldr (\n -> if n <= 0 then Nothing else Just (Tuple n (n - 1))) 10000 :: Array Int
  assertEqual { actual: length largeUnfoldr, expected: 10000 }
  assertEqual { actual: sum largeUnfoldr, expected: 50005000 }
  assertEqual { actual: U.unfoldr (\_ -> Nothing :: Maybe (Tuple Int Int)) 0, expected: Nothing :: Maybe Int }
  assertEqual { actual: U.unfoldr (\n -> Just (Tuple n (n + 1))) 7, expected: Just 7 }
  assertEqual { actual: U.unfoldr (\s -> Just (Tuple s (s <> "!"))) "hi", expected: Just "hi" }
  assertEqual { actual: U.unfoldr (\r -> Just (Tuple r r)) recA, expected: Just recA }

  log "Test unfoldr1"
  assertEqual { actual: U1.unfoldr1 (\n -> Tuple n Nothing) 42, expected: [42] }
  assertEqual { actual: U1.unfoldr1 (\n -> Tuple n (if n <= 1 then Nothing else Just (n - 1))) 4, expected: [4, 3, 2, 1] }
  assertEqual { actual: U1.unfoldr1 (\n -> Tuple ("v" <> show n) (if n <= 1 then Nothing else Just (n - 1))) 3, expected: ["v3", "v2", "v1"] }
  assertEqual
    { actual: U1.unfoldr1 (\n -> Tuple { id: n, label: "r" } (if n >= 2 then Nothing else Just (n + 1))) 1
    , expected: [{ id: 1, label: "r" }, { id: 2, label: "r" }]
    }
  let largeUnfoldr1 = U1.unfoldr1 (\n -> Tuple n (if n <= 1 then Nothing else Just (n - 1))) 10000 :: Array Int
  assertEqual { actual: length largeUnfoldr1, expected: 10000 }
  assertEqual { actual: sum largeUnfoldr1, expected: 50005000 }
  assertEqual { actual: U1.unfoldr1 (\n -> Tuple n (Just (n + 1))) 9, expected: Just 9 }
  assertEqual { actual: U1.unfoldr1 (\s -> Tuple s Nothing) "only", expected: Just "only" }
  assertEqual { actual: U1.unfoldr1 (\r -> Tuple r Nothing) recB, expected: Just recB }
  assertEqual { actual: U1.unfoldr1 (\n -> Tuple n Nothing) 1, expected: NonEmpty 1 [] }
  assertEqual { actual: U1.unfoldr1 (\n -> Tuple n (if n <= 1 then Nothing else Just (n - 1))) 3, expected: NonEmpty 3 [2, 1] }

  log "Test none"
  assert $ U.none == ([] :: Array Unit)
  assertEqual { actual: U.none :: Array Int, expected: [] }
  assertEqual { actual: U.none :: Array String, expected: [] }
  assertEqual { actual: U.none :: Array Item, expected: [] }
  assertEqual { actual: U.none :: Maybe Unit, expected: Nothing }
  assertEqual { actual: U.none :: Maybe Int, expected: Nothing }
  assertEqual { actual: U.none :: Maybe String, expected: Nothing }
  assertEqual { actual: U.none :: Maybe Item, expected: Nothing }

  log "Test singleton"
  assert $ U.singleton unit == [unit]
  assert $ U1.singleton unit == NonEmpty unit []
  assertEqual { actual: U.singleton 7 :: Array Int, expected: [7] }
  assertEqual { actual: U.singleton "foo" :: Array String, expected: ["foo"] }
  assertEqual { actual: U.singleton recA :: Array Item, expected: [recA] }
  assertEqual { actual: U.singleton 7 :: Maybe Int, expected: Just 7 }
  assertEqual { actual: U.singleton "foo" :: Maybe String, expected: Just "foo" }
  assertEqual { actual: U.singleton recA :: Maybe Item, expected: Just recA }
  assertEqual { actual: U1.singleton recB, expected: NonEmpty recB [] }

  log "Test replicate"
  assert $ U.replicate 0 "foo" == []
  assert $ U.replicate 3 "foo" == ["foo", "foo", "foo"]
  assertEqual { actual: U.replicate (-1) "foo" :: Array String, expected: [] }
  assertEqual { actual: U.replicate (-100) 1 :: Array Int, expected: [] }
  assertEqual { actual: U.replicate 1 42 :: Array Int, expected: [42] }
  assertEqual { actual: U.replicate 2 recA :: Array Item, expected: [recA, recA] }
  let largeRep = U.replicate 10000 recA :: Array Item
  assertEqual { actual: length largeRep, expected: 10000 }
  assert $ all (_ == recA) largeRep
  assertEqual { actual: U.replicate (-5) 1 :: Maybe Int, expected: Nothing }
  assertEqual { actual: U.replicate 0 "foo" :: Maybe String, expected: Nothing }
  assertEqual { actual: U.replicate 1 "foo" :: Maybe String, expected: Just "foo" }
  assertEqual { actual: U.replicate 5 recB :: Maybe Item, expected: Just recB }

  log "Test replicate1"
  assert $ U1.replicate1 0 "foo" == NonEmpty "foo" []
  assert $ U1.replicate1 3 "foo" == NonEmpty "foo" ["foo", "foo"]
  assertEqual { actual: U1.replicate1 (-5) "foo" :: NonEmpty Array String, expected: NonEmpty "foo" [] }
  assertEqual { actual: U1.replicate1 (-1) 7 :: Array Int, expected: [7] }
  assertEqual { actual: U1.replicate1 0 7 :: Array Int, expected: [7] }
  assertEqual { actual: U1.replicate1 1 7 :: Array Int, expected: [7] }
  assertEqual { actual: U1.replicate1 3 recA :: Array Item, expected: [recA, recA, recA] }
  let largeRep1 = U1.replicate1 10000 "x" :: Array String
  assertEqual { actual: length largeRep1, expected: 10000 }
  assert $ all (_ == "x") largeRep1
  assertEqual { actual: U1.replicate1 (-3) 9 :: Maybe Int, expected: Just 9 }
  assertEqual { actual: U1.replicate1 0 recB :: Maybe Item, expected: Just recB }
  assertEqual { actual: U1.replicate1 4 "ok" :: Maybe String, expected: Just "ok" }

  log "Test replicateA"
  assert $ U.replicateA 3 [1, 2] == [
    [1, 1, 1], [1, 1, 2], [1, 2, 1], [1, 2, 2],
    [2, 1, 1], [2, 1, 2], [2, 2, 1], [2, 2, 2]
  ]
  assertEqual { actual: U.replicateA 0 [1, 2] :: Array (Array Int), expected: [[]] }
  assertEqual { actual: U.replicateA (-2) [1, 2] :: Array (Array Int), expected: [[]] }
  assertEqual { actual: U.replicateA 2 ([] :: Array Int) :: Array (Array Int), expected: [] }
  assertEqual { actual: U.replicateA 0 ([] :: Array Int) :: Array (Array Int), expected: [[]] }
  assertEqual { actual: U.replicateA 3 (Just "x") :: Maybe (Array String), expected: Just ["x", "x", "x"] }
  assertEqual { actual: U.replicateA 2 (Just recA) :: Maybe (Array Item), expected: Just [recA, recA] }
  assertEqual { actual: U.replicateA 0 (Nothing :: Maybe Int) :: Maybe (Array Int), expected: Just [] }
  assertEqual { actual: U.replicateA (-1) (Nothing :: Maybe Int) :: Maybe (Array Int), expected: Just [] }
  assertEqual { actual: U.replicateA 3 (Nothing :: Maybe Int) :: Maybe (Array Int), expected: Nothing }
  assertEqual { actual: U.replicateA 0 [1, 2] :: Array (Maybe Int), expected: [Nothing] }
  assertEqual { actual: U.replicateA 2 [1, 2] :: Array (Maybe Int), expected: [Just 1, Just 2] }
  refA <- Ref.new 0
  resA0 <- U.replicateA 0 (nextCounter refA) :: Effect (Array Int)
  assertEqual { actual: resA0, expected: [] }
  resANeg <- U.replicateA (-3) (nextCounter refA) :: Effect (Array Int)
  assertEqual { actual: resANeg, expected: [] }
  resA4 <- U.replicateA 4 (nextCounter refA) :: Effect (Array Int)
  assertEqual { actual: resA4, expected: [1, 2, 3, 4] }

  log "Test replicate1A"
  assertEqual
    { actual: U1.replicate1A 3 [1, 2] :: Array (NonEmpty Array Int)
    , expected:
        [ NonEmpty 1 [1, 1], NonEmpty 1 [1, 2], NonEmpty 1 [2, 1], NonEmpty 1 [2, 2]
        , NonEmpty 2 [1, 1], NonEmpty 2 [1, 2], NonEmpty 2 [2, 1], NonEmpty 2 [2, 2]
        ]
    }
  assertEqual
    { actual: U1.replicate1A 0 [1, 2] :: Array (NonEmpty Array Int)
    , expected: [NonEmpty 1 [], NonEmpty 2 []]
    }
  assertEqual
    { actual: U1.replicate1A (-2) [1, 2] :: Array (NonEmpty Array Int)
    , expected: [NonEmpty 1 [], NonEmpty 2 []]
    }
  assertEqual
    { actual: U1.replicate1A 3 (Just recA) :: Maybe (NonEmpty Array Item)
    , expected: Just (NonEmpty recA [recA, recA])
    }
  assertEqual
    { actual: U1.replicate1A 0 (Just "a") :: Maybe (NonEmpty Array String)
    , expected: Just (NonEmpty "a" [])
    }
  assertEqual
    { actual: U1.replicate1A 0 (Nothing :: Maybe Int) :: Maybe (NonEmpty Array Int)
    , expected: Nothing
    }
  assertEqual
    { actual: U1.replicate1A (-1) (Nothing :: Maybe Int) :: Maybe (NonEmpty Array Int)
    , expected: Nothing
    }
  ref1A <- Ref.new 0
  res1A0 <- U1.replicate1A 0 (nextCounter ref1A) :: Effect (NonEmpty Array Int)
  assertEqual { actual: res1A0, expected: NonEmpty 1 [] }
  res1ANeg <- U1.replicate1A (-3) (nextCounter ref1A) :: Effect (NonEmpty Array Int)
  assertEqual { actual: res1ANeg, expected: NonEmpty 2 [] }
  res1A3 <- U1.replicate1A 3 (nextCounter ref1A) :: Effect (NonEmpty Array Int)
  assertEqual { actual: res1A3, expected: NonEmpty 3 [4, 5] }

  log "Test range"
  assert $ U1.range 1 0 == [1, 0]
  assert $ U1.range 0 0 == [0]
  assert $ U1.range 0 2 == [0, 1, 2]
  assert $ U1.range 1 0 == NonEmpty 1 [0]
  assert $ U1.range 0 0 == NonEmpty 0 []
  assert $ U1.range 0 2 == NonEmpty 0 [1, 2]
  assertEqual { actual: U1.range (-2) 2 :: Array Int, expected: [-2, -1, 0, 1, 2] }
  assertEqual { actual: U1.range 2 (-2) :: Array Int, expected: [2, 1, 0, -1, -2] }
  assertEqual { actual: U1.range (-5) (-5) :: Array Int, expected: [-5] }
  assertEqual { actual: U1.range 0 2 :: Maybe Int, expected: Just 0 }
  assertEqual { actual: U1.range 5 2 :: Maybe Int, expected: Just 5 }
  let largeRange = U1.range 1 10000 :: Array Int
  assertEqual { actual: length largeRange, expected: 10000 }
  assertEqual { actual: sum largeRange, expected: 50005000 }

  log "Test iterateN"
  assert $ U.iterateN 5 (_ + 1) 0 == [0, 1, 2, 3, 4]
  assertEqual { actual: U.iterateN (-2) (_ + 1) 10 :: Array Int, expected: [10] }
  assertEqual { actual: U.iterateN 0 (_ + 1) 10 :: Array Int, expected: [10] }
  assertEqual { actual: U.iterateN 1 (_ + 1) 10 :: Array Int, expected: [10] }
  assertEqual { actual: U.iterateN 4 (_ <> "!") "a" :: Array String, expected: ["a", "a!", "a!!", "a!!!"] }
  assertEqual
    { actual: U.iterateN 3 (\r -> r { id = r.id + 1 }) recA :: Array Item
    , expected: [{ id: 1, label: "alpha" }, { id: 2, label: "alpha" }, { id: 3, label: "alpha" }]
    }
  assertEqual { actual: U.iterateN 0 (_ + 1) 5 :: Maybe Int, expected: Just 5 }
  assertEqual { actual: U.iterateN 5 (_ + 1) 5 :: Maybe Int, expected: Just 5 }
  assertEqual { actual: U1.iterateN 3 (_ * 2) 1, expected: NonEmpty 1 [2, 4] }

  log "Test Maybe.toUnfoldable"
  assert $ U.fromMaybe (Just "a") == ["a"]
  assert $ U.fromMaybe (Nothing :: Maybe String) == []
  assertEqual { actual: U.fromMaybe (Just 42) :: Array Int, expected: [42] }
  assertEqual { actual: U.fromMaybe (Nothing :: Maybe Int) :: Array Int, expected: [] }
  assertEqual { actual: U.fromMaybe (Just recA) :: Array Item, expected: [recA] }
  assertEqual { actual: U.fromMaybe (Nothing :: Maybe Item) :: Array Item, expected: [] }
  assertEqual { actual: U.fromMaybe (Just 42) :: Maybe Int, expected: Just 42 }
  assertEqual { actual: U.fromMaybe (Nothing :: Maybe Int) :: Maybe Int, expected: Nothing }
  assertEqual { actual: U.fromMaybe (Just recB) :: Maybe Item, expected: Just recB }

  log "All done!"
