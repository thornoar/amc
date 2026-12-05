module Action.Simplify.Instances.IEX (simplify) where
import Object.Bundle
import Data.List (sortBy)
import Data.Ord (comparing)

simplify :: Object IEX -> Object IEX
simplify = preEval . rearrange

-- | Put an integer expression into a canonical order.
--
-- Sums and products are right-associated, and the operands of every sum and
-- product are sorted by 'operandKey': constant terms first, then powers of
-- variables in alphabetical order (a bare variable comes before the same
-- variable raised to a power), then all remaining terms in their original
-- order.
rearrange :: Object IEX -> Object IEX
rearrange (IConst v) = IConst v
rearrange (IVar name) = IVar name
rearrange (INeg e) = INeg (simplify e)
rearrange (ISum e1 e2) = foldr1 ISum $ sortBy (comparing operandKey) $ summands (ISum e1 e2)
rearrange (IProd e1 e2) = foldr1 IProd $ sortBy (comparing operandKey) $ factors (IProd e1 e2)
rearrange (IDiv e1 e2) = IDiv (simplify e1) (simplify e2)
rearrange (IMod e1 e2) = IMod (simplify e1) (simplify e2)
rearrange (IPow e1 e2) = IPow (simplify e1) (simplify e2)

-- | Flatten the top-level sum spine and rearrange every summand.
summands :: Object IEX -> [Object IEX]
summands (ISum e1 e2) = summands e1 ++ summands e2
summands e = [simplify e]

-- | Flatten the top-level product spine and rearrange every factor.
factors :: Object IEX -> [Object IEX]
factors (IProd e1 e2) = factors e1 ++ factors e2
factors e = [simplify e]

-- | Flatten an already simplified product into its factors.
productFactors :: Object IEX -> [Object IEX]
productFactors (IProd e1 e2) = productFactors e1 ++ productFactors e2
productFactors e = [e]

-- | Cancel matching factors from a numerator and a denominator.
cancelFactors :: [Object IEX] -> [Object IEX] -> ([Object IEX], [Object IEX])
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

-- | Sort key placing constants first, then variable powers (by variable name,
-- then by exponent), then everything else. The coefficient of a term is
-- ignored, so that like terms (e.g. @x@ and @4*x@) end up next to each other.
operandKey :: Object IEX -> (Int, String, Integer)
operandKey e = case snd (splitCoeff e) of
  IConst _ -> (0, "", 0)
  IVar name -> (1, name, 1)
  IPow (IVar name) (IConst pow) -> (1, name, pow)
  _ -> (2, "", 0)

-- | Split a summand into its integer coefficient and its remaining base.
splitCoeff :: Object IEX -> (Integer, Object IEX)
splitCoeff (IConst c) = (c, IConst 1)
splitCoeff (INeg e) = let (c, b) = splitCoeff e in (negate c, b)
splitCoeff (IProd e1 e2) =
  let (c1, b1) = splitCoeff e1
      (c2, b2) = splitCoeff e2
   in (c1 * c2, productOf [b1, b2])
splitCoeff e = (1, e)

-- | Build a right-associated product, dropping multiplicative identity @1@.
productOf :: [Object IEX] -> Object IEX
productOf es = case filter (/= IConst 1) es of
  [] -> IConst 1
  fs -> foldr1 IProd fs

-- | Build a coefficient times a base, dropping trivial cases.
buildCoeffTerm :: Object IEX -> Integer -> Object IEX
buildCoeffTerm _ 0 = IConst 0
buildCoeffTerm b 1 = b
buildCoeffTerm b (-1) = negateProd b
buildCoeffTerm b c | b == IConst 1 = IConst c
buildCoeffTerm b c = IProd (IConst c) b

-- | Decompose a monomial into a numeric coefficient and base/exponent pairs.
-- Explicit positive constant exponents are split; anything else is treated
-- as an atomic factor.
decomposeMonomial :: Object IEX -> (Integer, [(Object IEX, Integer)])
decomposeMonomial (IConst c) = (c, [])
decomposeMonomial (INeg e) =
  let (c, fs) = decomposeMonomial e
   in (negate c, fs)
decomposeMonomial (IProd e1 e2) =
  let (c1, f1) = decomposeMonomial e1
      (c2, f2) = decomposeMonomial e2
   in (c1 * c2, mergeExponents (f1 ++ f2))
decomposeMonomial (IPow b (IConst n))
  | n > 0 = (1, [(b, n)])
decomposeMonomial e = (1, [(e, 1)])

mergeExponents :: [(Object IEX, Integer)] -> [(Object IEX, Integer)]
mergeExponents = foldr add []
  where
    add (b, n) [] = [(b, n)]
    add (b, n) ((b', m) : rest)
      | b == b' = (b', n + m) : rest
      | otherwise = (b', m) : add (b, n) rest

lookupExponent :: Object IEX -> [(Object IEX, Integer)] -> Integer
lookupExponent _ [] = 0
lookupExponent b ((b', n) : rest)
  | b == b' = n
  | otherwise = lookupExponent b rest

-- | Check whether a monomial is an exact integer multiple of another.
monomialDivides :: Object IEX -> Object IEX -> Bool
monomialDivides num den =
  let (cn, fn) = decomposeMonomial num
      (cd, fd) = decomposeMonomial den
   in cd /= 0
        && cn `mod` cd == 0
        && all (\(b, n) -> lookupExponent b fn >= n) fd

buildMonomial :: Integer -> [(Object IEX, Integer)] -> Object IEX
buildMonomial c fs = buildCoeffTerm (productOf (map (\(b, n) -> buildPow b (IConst n)) fs)) c

removeFactorExponent :: Object IEX -> [(Object IEX, Integer)] -> Maybe (Integer, [(Object IEX, Integer)])
removeFactorExponent _ [] = Nothing
removeFactorExponent b ((b', n) : rest)
  | b == b' = Just (n, rest)
  | otherwise = do
      (n', rest') <- removeFactorExponent b rest
      pure (n', (b', n) : rest')

-- | Cancel matching bases by subtracting their minimum exponents.
cancelExponents :: [(Object IEX, Integer)] -> [(Object IEX, Integer)] -> ([(Object IEX, Integer)], [(Object IEX, Integer)])
cancelExponents = go
  where
    go [] ys = ([], ys)
    go xs [] = (xs, [])
    go ((b, n) : xs) ys = case removeFactorExponent b ys of
      Nothing ->
        let (xs', ys') = go xs ys
         in ((b, n) : xs', ys')
      Just (m, ys') ->
        let k = min n m
            xs' = if n > k then (b, n - k) : xs else xs
            ys'' = if m > k then (b, m - k) : ys' else ys'
         in go xs' ys''

-- | Cancel common factors and a common numeric factor from a quotient.
reduceQuotient :: Object IEX -> Object IEX -> Object IEX
reduceQuotient n d =
  let (cn, fn) = decomposeMonomial n
      (cd, fd) = decomposeMonomial d
   in if cd == 0
        then IDiv n d
        else
          let g = gcd cn cd
              (fn', fd') = cancelExponents fn fd
              n' = buildMonomial (cn `div` g) fn'
              d' = buildMonomial (cd `div` g) fd'
           in if g > 1 || fn' /= fn || fd' /= fd
                then preEval (IDiv n' d')
                else IDiv n d

-- | Build a base raised to a positive integer exponent.
buildPowerFactor :: Object IEX -> Integer -> Object IEX
buildPowerFactor b 1 = b
buildPowerFactor b n = IPow b (IConst n)

-- | Split two power-factor lists into their common factors and the two
-- remainders, cancelling each base down to its minimum exponent.
commonPowerLists :: [(Object IEX, Integer)] -> [(Object IEX, Integer)] -> ([Object IEX], [Object IEX], [Object IEX])
commonPowerLists = go
  where
    go [] ys = ([], [], map (uncurry buildPowerFactor) ys)
    go xs [] = ([], map (uncurry buildPowerFactor) xs, [])
    go ((b, n) : xs) ys = case removeFactorExponent b ys of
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
factorSum :: Integer -> Object IEX -> Integer -> Object IEX -> Maybe (Object IEX)
factorSum c1 b1 c2 b2
  | c1 == 0 || c2 == 0 = Nothing
  | null common && coeff == 1 = Nothing
  | null common && coeff == -1 = Nothing
  | inner == IConst 0 = Just (IConst 0)
  | coeff == -1 = Just (negateProd (productOf (common ++ [inner])))
  | otherwise = Just (productOf (IConst coeff : common ++ [inner]))
  where
    (common, r1, r2) =
      commonPowerLists (snd (decomposeMonomial b1)) (snd (decomposeMonomial b2))
    coeff
      | c1 < 0 && c2 < 0 = negate (gcd c1 c2)
      | otherwise = gcd c1 c2
    q1 = c1 `div` coeff
    q2 = c2 `div` coeff
    inner = combineSum (buildCoeffTerm (productOf r1) q1) (buildCoeffTerm (productOf r2) q2)

-- | Simplify an integer expression in canonical order
preEval :: Object IEX -> Object IEX
preEval (IConst v) = IConst v
preEval (IVar name) = IVar name
preEval (INeg (INeg e)) = preEval e
preEval (INeg (ISum e1 e2)) = preEval (ISum (INeg e1) (INeg e2))
preEval (INeg e) = case preEval e of
  IConst v -> IConst (negate v)
  IProd (IConst c) r -> IProd (IConst (negate c)) r
  e' -> INeg e'
preEval (ISum e1 e2) = case (preEval e1, preEval e2) of
  (f1, ISum f2 f3) -> case combineSum f1 f2 of
    ISum g1 g2 -> ISum g1 (ISum g2 f3)
    IConst 0 -> f3
    g1 -> ISum g1 f3
  (f1, f2) -> combineSum f1 f2
preEval (IProd e1 e2) = case (preEval e1, preEval e2) of
  (f1, IProd f2 f3) -> case combineProd f1 f2 of
    ISum g1 g2 -> IProd g1 (IProd g2 f3)
    g1 -> combineProd g1 f3
  (f1, f2) -> combineProd f1 f2
preEval (IDiv e1 e2) = case (preEval e1, preEval e2) of
  (IConst c1, IConst c2)
    | c2 /= 0 -> IConst (div c1 c2)
  (INeg a, INeg b) -> preEval (IDiv a b)
  (f1, f2)
    | f2 == IConst 0 -> IDiv f1 f2
    | f2 == IConst 1 -> f1
    | f2 == IConst (-1) -> negateProd f1
    | f1 == IConst 0 -> IConst 0
    | f1 == f2 -> IConst 1
    | otherwise ->
        let ns = productFactors f1
            ds = productFactors f2
            (ns', ds') = cancelFactors ns ds
         in if length ns' < length ns
              then case (ns', ds') of
                ([], []) -> IConst 1
                ([], _) -> preEval (IDiv (IConst 1) (productOf ds'))
                (_, []) -> productOf ns'
                _ -> preEval (IDiv (productOf ns') (productOf ds'))
              else case (splitPow f1, splitPow f2) of
                ((b1, p1), (b2, p2))
                  | b1 == b2 -> case preEval (ISum p1 (INeg p2)) of
                      IConst n
                        | n >= 0 -> buildPow b1 (IConst n)
                        | otherwise ->
                            preEval (IDiv (IConst 1) (buildPow b1 (IConst (negate n))))
                      _ -> reduceQuotient f1 f2
                _ -> reduceQuotient f1 f2
preEval (IMod e1 e2) = case (preEval e1, preEval e2) of
  (IConst c1, IConst c2)
    | c2 /= 0 -> IConst (mod c1 c2)
  (IMod a b, c) | b == c -> IMod a b
  (f1, f2)
    | f2 == IConst 0 -> IMod f1 f2
    | f2 == IConst 1 || f2 == IConst (-1) -> IConst 0
    | f1 == IConst 0 -> IConst 0
    | f1 == f2 -> IConst 0
    | monomialDivides f1 f2 -> IConst 0
    | otherwise -> IMod f1 f2
preEval (IPow e1 e2) = case (preEval e1, preEval e2) of
  (IConst c1, IConst c2)
    | c2 >= 0 -> IConst (c1 ^ c2)
  (IConst 1, _) -> IConst 1
  (_, IConst 0) -> IConst 1
  (f1, IConst 1) -> f1
  (INeg b, IConst n)
    | n >= 0 ->
        if even n
          then preEval (IPow b (IConst n))
          else preEval (INeg (IPow b (IConst n)))
  (IPow b p, f2) -> preEval (IPow b (IProd p f2))
  (f1, f2) -> IPow f1 f2
-- preEval _ = undefined

-- Take two summands and combine them as appropriate.
combineSum :: Object IEX -> Object IEX -> Object IEX
combineSum e1 e2
  | e1 == IConst 0 = e2
  | e2 == IConst 0 = e1
  | b1 == b2 = buildCoeffTerm b1 (c1 + c2)
  | otherwise = case factorSum c1 b1 c2 b2 of
      Just e -> e
      Nothing -> combineSumFactors e1 e2
  where
    (c1, b1) = splitCoeff e1
    (c2, b2) = splitCoeff e2

-- | Combine summands with different bases, factoring where possible.
combineSumFactors :: Object IEX -> Object IEX -> Object IEX
combineSumFactors (IConst 0) e = e
combineSumFactors e (IConst 0) = e
combineSumFactors (IConst c1) (IConst c2) = IConst $ c1 + c2
combineSumFactors (IConst c) e = ISum (IConst c) e
combineSumFactors (INeg e1) (INeg e2) = case (e1, e2) of
  (_, IProd f1 f2)
    | e1 == f2 -> preEval $ INeg $ IProd (ISum (IConst 1) f1) f2
  (IProd f1 f2, _)
    | f1 == e2 -> preEval $ INeg $ IProd (ISum (IConst 1) f1) f2
  _
    | e1 == e2 -> INeg $ IProd (IConst 2) e1
  _ -> ISum (INeg e1) (INeg e2)
combineSumFactors (INeg e1) e2 = case (e1, e2) of
  (_, IProd f1 f2)
    | e1 == f2 -> preEval $ IProd (ISum (IConst (-1)) f1) f2
  (IProd f1 f2, _)
    | f1 == e2 -> preEval $ IProd (ISum (IConst 1) (INeg f1)) f2
  _
    | e1 == e2 -> IConst 0
  _ -> ISum (INeg e1) e2
combineSumFactors e1 (INeg e2) = case (e1, e2) of
  (_, IProd f1 f2)
    | e1 == f2 -> preEval $ IProd (ISum (IConst 1) (INeg f1)) f2
  (IProd f1 f2, _)
    | f1 == e2 -> preEval $ IProd (ISum (IConst (-1)) f1) f2
  _
    | e1 == e2 -> IConst 0
  _ -> ISum e1 (INeg e2)
combineSumFactors e1 e2 = case (e1, e2) of
  (_, IProd f1 f2)
    | e1 == f2 -> preEval $ IProd (ISum (IConst 1) f1) f2
  (IProd f1 f2, _)
    | f1 == e2 -> preEval $ IProd (ISum (IConst 1) f1) f2
  _
    | e1 == e2 -> IProd (IConst 2) e1
  _ -> ISum e1 e2

-- | Split a factor into its base and exponent (a bare factor has exponent 1).
splitPow :: Object IEX -> (Object IEX, Object IEX)
splitPow (IPow b e) = (b, e)
splitPow e = (e, IConst 1)

-- | Build a power, dropping the trivial exponents 0 and 1.
buildPow :: Object IEX -> Object IEX -> Object IEX
buildPow _ (IConst 0) = IConst 1
buildPow b (IConst 1) = b
buildPow b e = IPow b e

-- | Negate a factor, folding the sign into a constant or coefficient.
negateProd :: Object IEX -> Object IEX
negateProd (INeg e) = e
negateProd (IConst c) = IConst (negate c)
negateProd (IProd (IConst c) r) = IProd (IConst (negate c)) r
negateProd (ISum e1 e2) = preEval (ISum (negateProd e1) (negateProd e2))
negateProd e = INeg e

-- | Take two multiplicands and combine them as appropriate
combineProd :: Object IEX -> Object IEX -> Object IEX
combineProd (IConst 0) _ = IConst 0
combineProd _ (IConst 0) = IConst 0
combineProd (IConst 1) e = e
combineProd e (IConst 1) = e
combineProd (IConst c1) (IConst c2) = IConst $ c1 * c2
combineProd (IConst (-1)) e = negateProd e
combineProd e (IConst (-1)) = negateProd e
combineProd (INeg e1) (INeg e2) = combineProd e1 e2
combineProd (INeg e1) e2 = INeg $ combineProd e1 e2
combineProd e1 (INeg e2) = INeg $ combineProd e1 e2
combineProd e1 e2 = case (splitPow e1, splitPow e2) of
  ((b1, p1), (b2, p2))
    | b1 == b2 -> buildPow b1 (preEval $ ISum p1 p2)
  _ -> IProd e1 e2
