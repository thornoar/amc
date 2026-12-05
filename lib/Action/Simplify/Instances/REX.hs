module Action.Simplify.Instances.REX (simplifyResult) where
import Object.Bundle
import Object.RealNumber
import Result
import Control.Monad ((<=<))
import Data.List (sortBy)
import Data.Ord (comparing)

-- | Simplify a real expression in canonical order.
--
-- Numeric constants (@In@ and @Dbl@) are evaluated as usual, but the
-- symbolic constants @PI@, @E@, and @GAMMA@ are treated like variables,
-- so that e.g. @pi + pi@ becomes @2*pi@ rather than a decimal approximation.
simplifyResult :: Object REX -> Result (Object REX)
simplifyResult = preEval <=< rearrange

addRN :: RealNumber -> RealNumber -> RealNumber
addRN (In a) (In b) = In (a + b)
addRN a b = Dbl (constToDouble a + constToDouble b)

mulRN :: RealNumber -> RealNumber -> RealNumber
mulRN (In a) (In b) = In (a * b)
mulRN a b = Dbl (constToDouble a * constToDouble b)

negRN :: RealNumber -> RealNumber
negRN (In a) = In (negate a)
negRN a = Dbl (negate (constToDouble a))

isZeroRN :: RealNumber -> Bool
isZeroRN (In 0) = True
isZeroRN (Dbl 0) = True
isZeroRN _ = False

isOneRN :: RealNumber -> Bool
isOneRN (In 1) = True
isOneRN (Dbl 1) = True
isOneRN _ = False

isMinusOneRN :: RealNumber -> Bool
isMinusOneRN (In (-1)) = True
isMinusOneRN (Dbl (-1)) = True
isMinusOneRN _ = False

isTwoRN :: RealNumber -> Bool
isTwoRN (In 2) = True
isTwoRN (Dbl 2) = True
isTwoRN _ = False

isNumericRN :: RealNumber -> Bool
isNumericRN (In _) = True
isNumericRN (Dbl _) = True
isNumericRN _ = False

-- | Read a numeric constant as an integer, when it has an exact integer value.
integerValueRN :: RealNumber -> Maybe Integer
integerValueRN (In n) = Just n
integerValueRN (Dbl d)
  | d == fromIntegral n = Just n
  | otherwise = Nothing
  where
    n = round d :: Integer
integerValueRN _ = Nothing

divRN :: RealNumber -> RealNumber -> Result RealNumber
divRN _ d | isZeroRN d = Error "division by zero"
divRN (In a) (In b)
  | a `mod` b == 0 = Content (In (a `div` b))
divRN a b = Content (Dbl (constToDouble a / constToDouble b))

powRN :: RealNumber -> RealNumber -> Result RealNumber
powRN _ e | isZeroRN e = Content (In 1)
powRN (In x) (In n)
  | n > 0 = Content (In (x ^ n))
  | x == 1 = Content (In 1)
  | x == -1 = Content (In (if even n then 1 else -1))
  | x == 0 = Error "division by zero"
  | otherwise = Content (Dbl (fromIntegral x ** fromIntegral n))
powRN b e =
  let v = constToDouble b ** constToDouble e
   in if isNaN v then Error "result is not a real number" else Content (Dbl v)

logRN :: RealNumber -> RealNumber -> Result RealNumber
logRN base x
  | constToDouble base <= 0 = Error "logarithm base must be positive"
  | constToDouble base == 1 = Error "logarithm base must not be one"
  | constToDouble x <= 0 = Error "logarithm argument must be positive"
  | isOneRN x = Content (In 0)
  | x == base = Content (In 1)
  | otherwise = Content (Dbl (logBase (constToDouble base) (constToDouble x)))

applyRN :: BuiltinFunction -> RealNumber -> Result RealNumber
applyRN Exp v = Content (Dbl (exp (constToDouble v)))
applyRN Ln v
  | constToDouble v <= 0 = Error "logarithm argument must be positive"
  | otherwise = Content (Dbl (log (constToDouble v)))
applyRN Sin v = Content (Dbl (sin (constToDouble v)))
applyRN Cos v = Content (Dbl (cos (constToDouble v)))
applyRN Tan v = Content (Dbl (tan (constToDouble v)))
applyRN Cot v
  | s == 0 = Error "cotangent is undefined"
  | otherwise = Content (Dbl (cos (constToDouble v) / s))
  where s = sin (constToDouble v)

isZeroObj :: Object REX -> Bool
isZeroObj (RConst c) = isZeroRN c
isZeroObj _ = False

isOneObj :: Object REX -> Bool
isOneObj (RConst c) = isOneRN c
isOneObj _ = False

isMinusOneObj :: Object REX -> Bool
isMinusOneObj (RConst c) = isMinusOneRN c
isMinusOneObj _ = False

-- | Check that a logarithm base is not a known invalid numeric constant.
isValidLogBase :: Object REX -> Bool
isValidLogBase (RConst c)
  | isNumericRN c = constToDouble c > 0 && constToDouble c /= 1
isValidLogBase _ = True

-- | Put an expression into a canonical order: sums and products are
-- right-associated and their operands are sorted by 'operandKey'.
rearrange :: Object REX -> Result (Object REX)
rearrange (RConst v) = Content (RConst v)
rearrange (RVar name) = Content (RVar name)
rearrange (RNeg e) = RNeg <$> simplifyResult e
rearrange (RSum e1 e2) = do
  es <- summands (RSum e1 e2)
  Content $ foldr1 RSum $ sortBy (comparing operandKey) es
rearrange (RProd e1 e2) = do
  es <- factors (RProd e1 e2)
  Content $ foldr1 RProd $ sortBy (comparing operandKey) es
rearrange (RDiv e1 e2) = RDiv <$> simplifyResult e1 <*> simplifyResult e2
rearrange (RInv e) = RInv <$> simplifyResult e
rearrange (RLog e1 e2) = RLog <$> simplifyResult e1 <*> simplifyResult e2
rearrange (RPow e1 e2) = RPow <$> simplifyResult e1 <*> simplifyResult e2
rearrange (RApp f e) = RApp f <$> simplifyResult e

-- | Flatten the top-level sum spine and simplify every summand.
summands :: Object REX -> Result [Object REX]
summands (RSum e1 e2) = (++) <$> summands e1 <*> summands e2
summands e = (: []) <$> simplifyResult e

-- | Flatten the top-level product spine and simplify every factor.
factors :: Object REX -> Result [Object REX]
factors (RProd e1 e2) = (++) <$> factors e1 <*> factors e2
factors e = (: []) <$> simplifyResult e

-- | Flatten an already simplified product into its factors.
productFactors :: Object REX -> [Object REX]
productFactors (RProd e1 e2) = productFactors e1 ++ productFactors e2
productFactors e = [e]

-- | Cancel matching factors from a numerator and a denominator.
cancelFactors :: [Object REX] -> [Object REX] -> ([Object REX], [Object REX])
cancelFactors [] ds = ([], ds)
cancelFactors ns [] = (ns, [])
cancelFactors (n : ns) ds = case removeFirst n ds of
  Just ds' -> cancelFactors ns ds'
  Nothing ->
    let (ns', ds') = cancelFactors ns ds
     in (n : ns', ds')
  where
    removeFirst _ [] = Nothing
    removeFirst x (y : ys)
      | x == y = Just ys
      | otherwise = (y :) <$> removeFirst x ys

-- | Sort key placing numeric constants first, then variables and symbolic
-- constants (by name, then by exponent), then everything else.
operandKey :: Object REX -> (Int, String, Double)
operandKey e = case snd (splitCoeff e) of
  RConst c | isNumericRN c -> (0, "", 0)
  RVar name -> (1, name, 1)
  RConst c -> (1, constName c, 1)
  RPow (RVar name) (RConst p) -> (1, name, constToDouble p)
  RPow (RConst c) (RConst p)
    | not (isNumericRN c) -> (1, constName c, constToDouble p)
  _ -> (2, "", 0)

constName :: RealNumber -> String
constName PI = "pi"
constName E = "e"
constName GAMMA = "gamma"
constName _ = ""

-- | Split a summand into its numeric coefficient and its remaining base.
splitCoeff :: Object REX -> (RealNumber, Object REX)
splitCoeff (RConst c) | isNumericRN c = (c, RConst (In 1))
splitCoeff (RNeg e) = let (c, b) = splitCoeff e in (negRN c, b)
splitCoeff (RProd e1 e2) =
  let (c1, b1) = splitCoeff e1
      (c2, b2) = splitCoeff e2
   in (mulRN c1 c2, productOf [b1, b2])
splitCoeff e = (In 1, e)

-- | Build a right-associated product, dropping multiplicative identity @1@.
productOf :: [Object REX] -> Object REX
productOf es = case filter (not . isOneObj) es of
  [] -> RConst (In 1)
  fs -> foldr1 RProd fs

-- | Build a coefficient times a base, dropping trivial cases.
buildCoeffTerm :: Object REX -> RealNumber -> Object REX
buildCoeffTerm _ c | isZeroRN c = RConst (In 0)
buildCoeffTerm b c | isOneRN c = b
buildCoeffTerm b c | isMinusOneRN c = negateProd b
buildCoeffTerm b c | isOneObj b = RConst c
buildCoeffTerm b c = RProd (RConst c) b

-- | Split a factor into its base and positive integer exponent when possible.
factorPower :: Object REX -> (Object REX, Integer)
factorPower (RPow b (RConst c))
  | Just n <- integerValueRN c, n > 0 = (b, n)
factorPower e = (e, 1)

mergePowerFactors :: [(Object REX, Integer)] -> [(Object REX, Integer)]
mergePowerFactors = foldr add []
  where
    add (b, n) [] = [(b, n)]
    add (b, n) ((b', m) : rest)
      | b == b' = (b', n + m) : rest
      | otherwise = (b', m) : add (b, n) rest

removePowerFactor :: Object REX -> [(Object REX, Integer)] -> Maybe (Integer, [(Object REX, Integer)])
removePowerFactor _ [] = Nothing
removePowerFactor b ((b', n) : rest)
  | b == b' = Just (n, rest)
  | otherwise = do
      (m, rest') <- removePowerFactor b rest
      pure (m, (b', n) : rest')

buildPowerFactor :: Object REX -> Integer -> Object REX
buildPowerFactor b 1 = b
buildPowerFactor b n = RPow b (RConst (In n))

-- | Split two power-factor lists into their common factors and remainders.
commonPowerLists :: [(Object REX, Integer)] -> [(Object REX, Integer)] -> ([Object REX], [Object REX], [Object REX])
commonPowerLists = go
  where
    go [] ys = ([], [], map (uncurry buildPowerFactor) ys)
    go xs [] = ([], map (uncurry buildPowerFactor) xs, [])
    go ((b, n) : xs) ys = case removePowerFactor b ys of
      Nothing ->
        let (cs, r1, r2) = go xs ys
         in (cs, buildPowerFactor b n : r1, r2)
      Just (m, ys') ->
        let k = min n m
            xrest = if n > k then [buildPowerFactor b (n - k)] else []
            yrest = if m > k then [buildPowerFactor b (m - k)] else []
            (cs, r1, r2) = go xs ys'
         in (buildPowerFactor b k : cs, xrest ++ r1, yrest ++ r2)

-- | Factor a common coefficient or common base out of two unlike summands.
factorSum :: RealNumber -> Object REX -> RealNumber -> Object REX -> Maybe (Object REX)
factorSum c1 b1 c2 b2
  | null common && isOneRN coeff = Nothing
  | isZeroObj inner = Just (RConst (In 0))
  | isMinusOneRN coeff = Just (negateProd (productOf (common ++ [inner])))
  | otherwise = Just (productOf (coeffFactor ++ common ++ [inner]))
  where
    (common, r1, r2) =
      commonPowerLists
        (mergePowerFactors (map factorPower (productFactors b1)))
        (mergePowerFactors (map factorPower (productFactors b2)))
    opposite = c2 == negRN c1
    coeff
      | c1 == c2 = c1
      | opposite = c1
      | otherwise = In 1
    effC1 = if isOneRN coeff then c1 else In 1
    effC2
      | not (isOneRN coeff) = if opposite then In (-1) else In 1
      | otherwise = c2
    coeffFactor = if isOneRN coeff then [] else [RConst coeff]
    inner = combineSum (buildCoeffTerm (productOf r1) effC1) (buildCoeffTerm (productOf r2) effC2)

-- | If an expression is @f(x)^2@, return @x@.
squareArg :: BuiltinFunction -> Object REX -> Maybe (Object REX)
squareArg fun (RPow (RApp f x) (RConst p))
  | f == fun && isTwoRN p = Just x
squareArg _ _ = Nothing

-- | Recognize @c*sin(x)^2 + c*cos(x)^2 = c@ in either order.
pythagorean :: RealNumber -> Object REX -> RealNumber -> Object REX -> Maybe (Object REX)
pythagorean c1 b1 c2 b2
  | c1 == c2, Just x <- squareArg Sin b1, Just y <- squareArg Cos b2, x == y =
      Just (RConst c1)
  | c1 == c2, Just y <- squareArg Cos b1, Just x <- squareArg Sin b2, x == y =
      Just (RConst c1)
  | otherwise = Nothing

-- | Combine two terms with the same denominator: @a/d + b/d = (a+b)/d@.
commonDenominator :: RealNumber -> Object REX -> RealNumber -> Object REX -> Maybe (Object REX)
commonDenominator c1 b1 c2 b2 = case (b1, b2) of
  (RDiv n1 d1, RDiv n2 d2) | d1 == d2 ->
    let n = combineSum (buildCoeffTerm n1 c1) (buildCoeffTerm n2 c2)
     in Just (if isZeroObj n then RConst (In 0) else RDiv n d1)
  _ -> Nothing

-- | Simplify an expression in canonical order.
preEval :: Object REX -> Result (Object REX)
preEval (RConst v) = Content (RConst v)
preEval (RVar name) = Content (RVar name)
preEval (RNeg (RNeg e)) = preEval e
preEval (RNeg (RSum e1 e2)) = preEval (RSum (RNeg e1) (RNeg e2))
preEval (RNeg e) = preEval e >>= \e' -> Content $ case e' of
  RConst c | isNumericRN c -> RConst (negRN c)
  RProd (RConst c) r | isNumericRN c -> RProd (RConst (negRN c)) r
  e'' -> RNeg e''
preEval (RSum e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case f2 of
    RSum f2' f3 -> case combineSum f1 f2' of
      RSum g1 g2 -> Content (RSum g1 (RSum g2 f3))
      RConst c | isZeroRN c -> Content f3
      g1 -> Content (RSum g1 f3)
    _ -> Content (combineSum f1 f2)
preEval (RProd e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case f2 of
    RProd f2' f3 -> do
      g1 <- combineProd f1 f2'
      case g1 of
        RSum g2 g3 -> Content (RProd g2 (RProd g3 f3))
        g1' -> combineProd g1' f3
    _ -> combineProd f1 f2
preEval (RDiv e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case (f1, f2) of
    (RConst c1, RConst c2)
      | isNumericRN c1 && isNumericRN c2 -> RConst <$> divRN c1 c2
    _ | isZeroObj f2 -> Error "division by zero"
    _ | isOneObj f2 -> Content f1
    _ | isMinusOneObj f2 -> Content (negateProd f1)
    _ | isZeroObj f1 -> Content (RConst (In 0))
    (RNeg a, RNeg b) -> preEval (RDiv a b)
    (a, RNeg b) -> preEval (RDiv (RNeg a) b)
    (RApp Exp a, RApp Exp b) -> preEval (RApp Exp (RSum a (RNeg b)))
    (RApp Sin a, RApp Cos b) | a == b -> Content (RApp Tan a)
    (RApp Cos a, RApp Sin b) | a == b -> Content (RApp Cot a)
    _ | f1 == f2 -> Content (RConst (In 1))
    _ ->
      let ns = productFactors f1
          ds = productFactors f2
          (ns', ds') = cancelFactors ns ds
       in if length ns' < length ns
            then case (ns', ds') of
              ([], []) -> Content (RConst (In 1))
              ([], _) -> preEval (RInv (productOf ds'))
              (_, []) -> Content (productOf ns')
              _ -> preEval (RDiv (productOf ns') (productOf ds'))
            else case (splitPow f1, splitPow f2) of
              ((b1, p1), (b2, p2))
                | b1 == b2 -> preEval (RPow b1 (RSum p1 (RNeg p2)))
              _ -> Content (RDiv f1 f2)
preEval (RInv e) = preEval (RDiv (RConst (In 1)) e)
preEval (RLog e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case (f1, f2) of
    (RConst c1, RConst c2)
      | isNumericRN c1 && isNumericRN c2 -> RConst <$> logRN c1 c2
    _ | not (isValidLogBase f1) -> Content (RLog f1 f2)
    _ | isOneObj f2 -> Content (RConst (In 0))
    _ | f1 == f2 -> Content (RConst (In 1))
    _ -> case f2 of
      RDiv (RConst c) x | isOneRN c -> preEval (RNeg (RLog f1 x))
      _ -> case splitPow f2 of
        (b, p) | b == f1 -> Content p
        _ -> Content (RLog f1 f2)
preEval (RPow e1 e2) = do
  f1 <- preEval e1
  f2 <- preEval e2
  case (f1, f2) of
    (RConst c1, RConst c2)
      | isNumericRN c1 && isNumericRN c2 -> RConst <$> powRN c1 c2
    (RConst c, _) | isOneRN c -> Content (RConst (In 1))
    (_, RConst c) | isZeroRN c -> Content (RConst (In 1))
    (_, RConst c) | isOneRN c -> Content f1
    (RConst b, RApp Ln x) | b == E -> Content x
    (RNeg b, RConst c)
      | Just n <- integerValueRN c ->
          if even n
            then preEval (RPow b f2)
            else preEval (RNeg (RPow b f2))
    (RPow b p, _) -> preEval (RPow b (RProd p f2))
    _ -> Content (RPow f1 f2)
preEval (RApp fun e) = preEval e >>= \e' -> case e' of
  RConst E | fun == Ln -> Content (RConst (In 1))
  RConst c | fun == Ln && isOneRN c -> Content (RConst (In 0))
  RConst c | isNumericRN c -> RConst <$> applyRN fun c
  RPow (RConst b) p | fun == Ln && b == E -> Content p
  RApp Exp x | fun == Ln -> Content x
  RApp Ln x | fun == Exp -> Content x
  RDiv (RConst c) x | fun == Ln && isOneRN c ->
    preEval (RNeg (RApp Ln x))
  RNeg x
    | fun == Sin || fun == Tan || fun == Cot ->
        preEval (RNeg (RApp fun x))
    | fun == Cos -> preEval (RApp fun x)
  _ -> Content (RApp fun e')

-- | Take two summands and combine them as appropriate.
combineSum :: Object REX -> Object REX -> Object REX
combineSum e1 e2
  | isZeroObj e1 = e2
  | isZeroObj e2 = e1
  | b1 == b2 = buildCoeffTerm b1 (addRN c1 c2)
  | Just e <- pythagorean c1 b1 c2 b2 = e
  | Just e <- commonDenominator c1 b1 c2 b2 = e
  | otherwise = case factorSum c1 b1 c2 b2 of
      Just e -> e
      Nothing -> RSum e1 e2
  where
    (c1, b1) = splitCoeff e1
    (c2, b2) = splitCoeff e2

-- | Split a factor into its base and exponent. A bare factor has exponent 1,
-- while a reciprocal has exponent -1.
splitPow :: Object REX -> (Object REX, Object REX)
splitPow (RPow b e) = (b, e)
splitPow (RInv b) = (b, RConst (In (-1)))
splitPow (RDiv a b) | isOneObj a = (b, RConst (In (-1)))
splitPow e = (e, RConst (In 1))

-- | Build a power, dropping the trivial exponents 0 and 1.
buildPow :: Object REX -> Object REX -> Object REX
buildPow _ e | isZeroObj e = RConst (In 1)
buildPow b e | isOneObj e = b
buildPow b e = RPow b e

-- | Negate a factor, folding the sign into a constant or coefficient.
negateProd :: Object REX -> Object REX
negateProd (RNeg e) = e
negateProd (RConst c) | isNumericRN c = RConst (negRN c)
negateProd (RProd (RConst c) r) | isNumericRN c = RProd (RConst (negRN c)) r
negateProd (RSum e1 e2) = RSum (negateProd e1) (negateProd e2)
negateProd e = RNeg e

-- | Take two multiplicands and combine them as appropriate.
combineProd :: Object REX -> Object REX -> Result (Object REX)
combineProd e1 e2
  | isZeroObj e1 || isZeroObj e2 = Content (RConst (In 0))
  | isOneObj e1 = Content e2
  | isOneObj e2 = Content e1
  | otherwise = case (e1, e2) of
      (RConst c1, RConst c2)
        | isNumericRN c1 && isNumericRN c2 -> Content (RConst (mulRN c1 c2))
      (RNeg a, RNeg b) -> combineProd a b
      (RNeg a, b) -> negateProd <$> combineProd a b
      (a, RNeg b) -> negateProd <$> combineProd a b
      (RConst c, b) | isMinusOneRN c -> Content (negateProd b)
      (a, RConst c) | isMinusOneRN c -> Content (negateProd a)
      (RApp Exp a, RApp Exp b) -> preEval (RApp Exp (RSum a b))
      (RApp Tan a, RApp Cot b) | a == b -> Content (RConst (In 1))
      (RApp Cot a, RApp Tan b) | a == b -> Content (RConst (In 1))
      (RApp Sin a, RApp Cot b) | a == b -> preEval (RApp Cos a)
      (RApp Cot a, RApp Sin b) | a == b -> preEval (RApp Cos a)
      (RApp Cos a, RApp Tan b) | a == b -> preEval (RApp Sin a)
      (RApp Tan a, RApp Cos b) | a == b -> preEval (RApp Sin a)
      _ -> case (splitPow e1, splitPow e2) of
        ((b1, p1), (b2, p2))
          | b1 == b2 -> buildPow b1 <$> preEval (RSum p1 p2)
        _ -> Content (RProd e1 e2)
