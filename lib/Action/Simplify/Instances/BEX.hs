module Action.Simplify.Instances.BEX (simplifyResult) where

import Object.Bundle
import Result
import Control.Monad ((<=<))
import Data.List (sortBy)
import Data.Ord (comparing)

simplifyResult :: Object BEX -> Result (Object BEX)
simplifyResult = preEval <=< rearrange

rearrange :: Object BEX -> Result (Object BEX)
rearrange (BConst v) = Content (BConst v)
rearrange (BVar name) = Content (BVar name)
rearrange (BNot (BEquiv e1 e2)) = BXor <$> simplifyResult e1 <*> simplifyResult e2
rearrange (BNot e) = BNot <$> simplifyResult e
rearrange (BAnd e1 e2) = do
  es <- conjuncts (BAnd e1 e2)
  Content $ foldr1 BAnd $ sortBy (comparing operandKey) es
rearrange (BOr e1 e2) = do
  es <- disjuncts (BOr e1 e2)
  Content $ foldr1 BOr $ sortBy (comparing operandKey) es
rearrange (BXor e1 e2) = do
  es <- xors (BXor e1 e2)
  Content $ foldr1 BXor $ sortBy (comparing operandKey) es
rearrange (BImpl e1 e2) = BImpl <$> simplifyResult e1 <*> simplifyResult e2
rearrange (BEquiv e1 e2) = BEquiv <$> simplifyResult e1 <*> simplifyResult e2

conjuncts :: Object BEX -> Result [Object BEX]
conjuncts (BAnd e1 e2) = (++) <$> conjuncts e1 <*> conjuncts e2
conjuncts e = (: []) <$> simplifyResult e

disjuncts :: Object BEX -> Result [Object BEX]
disjuncts (BOr e1 e2) = (++) <$> disjuncts e1 <*> disjuncts e2
disjuncts e = (: []) <$> simplifyResult e

xors :: Object BEX -> Result [Object BEX]
xors (BXor e1 e2) = (++) <$> xors e1 <*> xors e2
xors e = (: []) <$> simplifyResult e

operandKey :: Object BEX -> (Int, String)
operandKey (BConst True) = (0, "1")
operandKey (BConst False) = (0, "0")
operandKey (BVar name) = (1, name)
operandKey (BNot (BVar name)) = (1, '¬' : name)
operandKey e = (2, show e)

isTrue :: Object BEX -> Bool
isTrue (BConst True) = True
isTrue _ = False

isFalse :: Object BEX -> Bool
isFalse (BConst False) = True
isFalse _ = False

-- | Negate an expression, cancelling a double negation.
complement :: Object BEX -> Object BEX
complement (BNot e) = e
complement e = BNot e

orOperands :: Object BEX -> [Object BEX]
orOperands (BOr e1 e2) = orOperands e1 ++ orOperands e2
orOperands e = [e]

andOperands :: Object BEX -> [Object BEX]
andOperands (BAnd e1 e2) = andOperands e1 ++ andOperands e2
andOperands e = [e]

orOf :: [Object BEX] -> Object BEX
orOf [] = BConst False
orOf es = foldr1 BOr es

andOf :: [Object BEX] -> Object BEX
andOf [] = BConst True
andOf es = foldr1 BAnd es

removeFirst :: Eq a => a -> [a] -> Maybe [a]
removeFirst _ [] = Nothing
removeFirst x (y : ys)
  | x == y = Just ys
  | otherwise = (y :) <$> removeFirst x ys

-- | Split two lists into their common elements and the two remainders.
commonOperands :: Eq a => [a] -> [a] -> ([a], [a], [a])
commonOperands = go []
  where
    go cs [] ys = (reverse cs, [], ys)
    go cs xs [] = (reverse cs, xs, [])
    go cs (x : xs) ys = case removeFirst x ys of
      Just ys' -> go (x : cs) xs ys'
      Nothing ->
        let (cs', xs', ys'') = go cs xs ys
         in (cs', x : xs', ys'')

-- | Apply absorption to an AND whose second operand is an OR:
-- @x ∧ (x ∨ y) = x@ and @x ∧ (¬x ∨ y) = x ∧ y@.
absorbAnd :: Object BEX -> Object BEX -> Maybe (Object BEX)
absorbAnd e (BOr e1 e2) =
  let ds = orOperands (BOr e1 e2)
   in if e `elem` ds
        then Just e
        else case removeFirst (complement e) ds of
          Just ds' -> Just (BAnd e (orOf ds'))
          Nothing -> Nothing
absorbAnd _ _ = Nothing

-- | Apply absorption to an OR whose second operand is an AND:
-- @x ∨ (x ∧ y) = x@ and @x ∨ (¬x ∧ y) = x ∨ y@.
absorbOr :: Object BEX -> Object BEX -> Maybe (Object BEX)
absorbOr e (BAnd e1 e2) =
  let cs = andOperands (BAnd e1 e2)
   in if e `elem` cs
        then Just e
        else case removeFirst (complement e) cs of
          Just cs' -> Just (BOr e (andOf cs'))
          Nothing -> Nothing
absorbOr _ _ = Nothing

-- | Factor a common disjunct out of an AND of ORs:
-- @(a ∨ x) ∧ (a ∨ y) = a ∨ (x ∧ y)@.
factorOrsInAnd :: Object BEX -> Object BEX -> Maybe (Object BEX)
factorOrsInAnd e1@(BOr _ _) e2@(BOr _ _) =
  let (common, r1, r2) = commonOperands (orOperands e1) (orOperands e2)
   in if null common
        then Nothing
        else Just (orOf (common ++ [BAnd (orOf r1) (orOf r2)]))
factorOrsInAnd _ _ = Nothing

-- | Factor a common conjunct out of an OR of ANDs:
-- @(a ∧ x) ∨ (a ∧ y) = a ∧ (x ∨ y)@.
factorAndsInOr :: Object BEX -> Object BEX -> Maybe (Object BEX)
factorAndsInOr e1@(BAnd _ _) e2@(BAnd _ _) =
  let (common, r1, r2) = commonOperands (andOperands e1) (andOperands e2)
   in if null common
        then Nothing
        else Just (andOf (common ++ [BOr (andOf r1) (andOf r2)]))
factorAndsInOr _ _ = Nothing

-- | Simplifications for an implication whose operands are not constants.
implicationAbsorption :: Object BEX -> Object BEX -> Maybe (Object BEX)
implicationAbsorption e1 e2 = case e1 of
  BAnd _ _ | e2 `elem` andOperands e1 -> Just (BConst True)
  BOr _ _ | e2 `elem` orOperands e1 ->
    Just (BImpl (orOf (removeEq e2 (orOperands e1))) e2)
  _ -> case e2 of
    BOr _ _ | e1 `elem` orOperands e2 -> Just (BConst True)
    BAnd _ _ | e1 `elem` andOperands e2 ->
      Just (BImpl e1 (andOf (removeEq e1 (andOperands e2))))
    _ -> Nothing
  where
    removeEq x xs = maybe xs id (removeFirst x xs)

preEval :: Object BEX -> Result (Object BEX)
preEval (BConst v) = Content (BConst v)
preEval (BVar name) = Content (BVar name)
preEval (BNot (BNot e)) = preEval e
preEval (BNot (BEquiv a b)) = do
  fa <- preEval a
  fb <- preEval b
  combineXor fa fb
preEval (BNot e) = do
  e' <- preEval e
  case e' of
    BConst True -> Content (BConst False)
    BConst False -> Content (BConst True)
    BNot e'' -> preEval e''
    BAnd a b -> preEval (BOr (BNot a) (BNot b))
    BOr a b -> preEval (BAnd (BNot a) (BNot b))
    BImpl a b -> preEval (BAnd a (BNot b))
    BEquiv a b -> Content (BXor a b)
    BXor a b -> Content (BEquiv a b)
    e'' -> Content (BNot e'')
preEval (BAnd e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case f2 of
    BAnd f2' f3 -> do
      g1 <- combineAnd f1 f2'
      case g1 of
        BAnd g2 g3 -> Content (BAnd g2 (BAnd g3 f3))
        BConst False -> Content (BConst False)
        g1' -> combineAnd g1' f3
    _ -> combineAnd f1 f2
preEval (BOr e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case f2 of
    BOr f2' f3 -> do
      g1 <- combineOr f1 f2'
      case g1 of
        BOr g2 g3 -> Content (BOr g2 (BOr g3 f3))
        BConst True -> Content (BConst True)
        g1' -> combineOr g1' f3
    _ -> combineOr f1 f2
preEval (BXor e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case f2 of
    BXor f2' f3 -> do
      g1 <- combineXor f1 f2'
      case g1 of
        BXor g2 g3 -> Content (BXor g2 (BXor g3 f3))
        g1' -> combineXor g1' f3
    _ -> combineXor f1 f2
preEval (BImpl e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case (f1, f2) of
    (BConst False, _) -> Content (BConst True)
    (_, BConst True) -> Content (BConst True)
    (BConst True, e) -> Content e
    (e, BConst False) -> preEval (BNot e)
    (e1', e2') | e1' == e2' -> Content (BConst True)
    (BNot a, b) | a == b -> Content f2
    (a, BNot b) | a == b -> preEval (BNot a)
    _ -> case implicationAbsorption f1 f2 of
      Just r -> preEval r
      Nothing -> preEval (BOr (BNot f1) f2)
preEval (BEquiv e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case (f1, f2) of
    (BConst b1, BConst b2) -> Content (BConst (b1 == b2))
    (BConst True, e) -> Content e
    (e, BConst True) -> Content e
    (BConst False, e) -> preEval (BNot e)
    (e, BConst False) -> preEval (BNot e)
    (e1', e2') | e1' == e2' -> Content (BConst True)
    (BNot a, b) | a == b -> Content (BConst False)
    (a, BNot b) | a == b -> Content (BConst False)
    _ -> preEval (BAnd (BOr (BNot f1) f2) (BOr f1 (BNot f2)))

combineAnd :: Object BEX -> Object BEX -> Result (Object BEX)
combineAnd e1 e2
  | isFalse e1 || isFalse e2 = Content (BConst False)
  | isTrue e1 = Content e2
  | isTrue e2 = Content e1
  | e1 == e2 = Content e1
  | otherwise = case (e1, e2) of
      (BNot a, b) | a == b -> Content (BConst False)
      (a, BNot b) | a == b -> Content (BConst False)
      _ -> case factorOrsInAnd e1 e2 of
        Just r -> preEval r
        Nothing -> case absorbAnd e1 e2 of
          Just r -> Content r
          Nothing -> case absorbAnd e2 e1 of
            Just r -> Content r
            Nothing -> Content (BAnd e1 e2)

combineOr :: Object BEX -> Object BEX -> Result (Object BEX)
combineOr e1 e2
  | isTrue e1 || isTrue e2 = Content (BConst True)
  | isFalse e1 = Content e2
  | isFalse e2 = Content e1
  | e1 == e2 = Content e1
  | otherwise = case (e1, e2) of
      (BNot a, b) | a == b -> Content (BConst True)
      (a, BNot b) | a == b -> Content (BConst True)
      _ -> case factorAndsInOr e1 e2 of
        Just r -> preEval r
        Nothing -> case absorbOr e1 e2 of
          Just r -> Content r
          Nothing -> case absorbOr e2 e1 of
            Just r -> Content r
            Nothing -> Content (BOr e1 e2)

combineXor :: Object BEX -> Object BEX -> Result (Object BEX)
combineXor e1 e2
  | isFalse e1 = Content e2
  | isFalse e2 = Content e1
  | isTrue e1 = do
      e2' <- preEval (BNot e2)
      Content e2'
  | isTrue e2 = do
      e1' <- preEval (BNot e1)
      Content e1'
  | e1 == e2 = Content (BConst False)
  | otherwise = case (e1, e2) of
      (BNot a, b) | a == b -> Content (BConst True)
      (a, BNot b) | a == b -> Content (BConst True)
      (BNot a, BNot b) -> combineXor a b
      _ -> Content (BXor e1 e2)
