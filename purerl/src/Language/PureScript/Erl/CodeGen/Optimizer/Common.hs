{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
module Language.PureScript.Erl.CodeGen.Optimizer.Common where

import Data.Bifunctor (bimap, second)
import Control.Monad.State.Strict (State, put, runState)
import Data.List (unsnoc)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Language.PureScript.Erl.CodeGen.AST
import Language.PureScript.Erl.CodeGen.Common (atomPS)
import Language.PureScript.PSString (PSString)
import Prelude.Compat

{-# INLINE isFn #-}
isFn :: (Text, Text) -> Erl -> Bool
isFn (moduleName, fnName) (EApp _ (EAtomLiteral (Atom (Just x) y)) []) =
  x == moduleName && y == fnName
isFn _ _ = False

{-# INLINE isDict #-}
isDict :: (Text, PSString) -> Erl -> Bool
isDict (moduleName, dictName) (EApp _ (EAtomLiteral (Atom (Just x) y)) []) = x == moduleName && y == atomPS dictName
isDict _ _ = False

{-# INLINE isUncurriedFn #-}
isUncurriedFn :: (Text, PSString) -> Erl -> Bool
isUncurriedFn = isFnName

{-# INLINE isFnName #-}
isFnName :: (Text, PSString) -> Erl -> Bool
isFnName (moduleName, dictName) (EAtomLiteral (Atom (Just x) y)) = x == moduleName && y == atomPS dictName
isFnName _ _ = False

{-# INLINE isUncurriedFn' #-}
isUncurriedFn' :: (Text, Text) -> Erl -> Bool
isUncurriedFn' (moduleName, fnName) (EAtomLiteral (Atom (Just x) y)) = x == moduleName && y == fnName
isUncurriedFn' _ _ = False

-- | Applies the functions last to first, like @foldl1 (.)@, but strictly: composing them lazily
-- allocates a thunk for every function on every call.
applyAll :: [a -> a] -> a -> a
applyAll fs = let rs = reverse fs in go rs
  where
    go [] !e = e
    go (r : rest) !e = go rest (r e)


-- Check if var x occurs in expression
occurs :: Text -> Erl -> Bool
occurs x =
  snd . flip runState False . everywhereOnErlTopDownM go
  where
    go :: Erl -> State Bool Erl
    go e@(EVar x') | x == x' = do
      put True
      pure e
    go e = pure e


-- TODO figure this into generic traversal with context pattern
replaceIdents :: [(Text, Erl)] -> Erl -> Erl
replaceIdents unfilteredVars = go
  where
    vars = filter (\(k,v) -> k /= "_") unfilteredVars
    -- Placeholder
    f :: Erl -> Erl
    f = id

    go :: Erl -> Erl
    go (EFunFull fname args) = f $ EFunFull fname $ map goFunHead args
    go (ECaseOf e binds) = f $ ECaseOf (go e) $ map goCase binds
    go (EUnary op e) = f $ EUnary op (go e)
    go (EBinary op e1 e2) = f $ EBinary op (go e1) (go e2)
    go (EFunctionDef t ssann a ss e) = f $ EFunctionDef t ssann a ss (go e)
    go (EVarBind x e) = f $ EVarBind x (go e)
    go (EBind x e) = f $ EBind (go x) (go e)
    go (EApp meta e es) = f $ EApp meta (go e) (map go es)
    go (EBlock es) = f $ EBlock (map go es)
    go (ETupleLiteral es) = f $ ETupleLiteral (map go es)
    go (EMapLiteral binds) = f $ EMapLiteral $ map (second go) binds
    go (EMapPattern binds) = f $ EMapPattern $ map (bimap go go) binds
    go (EMapUpdate e binds) = f $ EMapUpdate (go e) $ map (second go) binds
    go (EListLiteral es) = f $ EListLiteral (map go es)
    go (EListCons es e) = f $ EListCons (map go es) (go e)
    go (EBinPrefix s e) = f $ EBinPrefix s (go e)
    go (ETryAnyAny e1 e2) = f $ ETryAnyAny (go e1) (go e2)
    go (EAndThen e1 e2) = f $ EAndThen (go e1) (go e2)
    go (ELet e1 e2) = f $ ELet (go e1) (go e2)
    go v@(EVar var) = fromMaybe v $ lookup var vars
    go (ERawErlangSource fmt binds) = f $ ERawErlangSource fmt $ map (second go) binds
    go (EMaybe kind steps final) = f $ EMaybe kind (map (bimap (fmap go) go) steps) (go final)
    go other = other

    -- -- Vars are *not* fresh inf case binders
    goCase :: (EBinder, Erl) -> (EBinder, Erl)
    goCase (EBinder e, e') = (EBinder (go e), go e')
    -- goCase (EGuardedBinder e (Guard eg), e') = (EGuardedBinder (go e) (Guard $ go eg), go e')

    goFunHead :: (EFunBinder, Erl) -> (EFunBinder, Erl)
    goFunHead (EFunBinder es, e) = (EFunBinder es, replaceIdents vars' e)
      where
        vars' = filter (\(var, _) -> not $ any (occurs var) es) vars
{-
    goFunHead (EFunBinder es g, e) = (EFunBinder es g', replaceIdents vars' e)
      where
        vars' = filter (\(var, _) -> not $ any (occurs var) es) vars
        g' = (\(Guard eg) -> Just $ Guard $ replaceIdents vars' eg) =<< g
-}

-- | Replaces the variables of every case arm's pattern, and of the patterns in function heads, that the body
-- doesn't use by @_@. A parameter that is just a variable keeps its name.
dropUnusedCaseBinders :: Erl -> Erl
dropUnusedCaseBinders = everywhereOnErl $ \case
  ECaseOf s arms -> ECaseOf s [(EBinder (dropUnusedIn rhs pat), rhs) | (EBinder pat, rhs) <- arms]
  EFunFull name clauses -> EFunFull name [(EFunBinder (map (head' rhs) hs), rhs) | (EFunBinder hs, rhs) <- clauses]
  EFunctionDef t ss a hs body -> EFunctionDef t ss a (map (head' body) hs) body
  e -> e
  where
    head' rhs = \case
      EVar v -> EVar v
      pat -> dropUnusedIn rhs pat

-- | The pattern with the variables that @rhs@ doesn't use replaced by @_@. Map keys are uses, not binders.
dropUnusedIn :: Erl -> Erl -> Erl
dropUnusedIn rhs = go
  where
    used = everything Set.union (\case EVar v -> Set.singleton v; _ -> Set.empty) rhs
    go = \case
      EVar v | v /= "_", not (v `Set.member` used) -> EVar "_"
      ETupleLiteral es -> ETupleLiteral (map go es)
      EListLiteral es -> EListLiteral (map go es)
      EListCons es e -> EListCons (map go es) (go e)
      EMapPattern kvs -> EMapPattern (map (second go) kvs)
      EBind (EVar v) p | not (v `Set.member` used) -> go p
      EBind a b -> EBind a (go b)
      e -> e

-- | A case that ends with a catch-all arm running a case on the same scrutinee is one case.
mergeDefaultCases :: Erl -> Erl
mergeDefaultCases = everywhereOnErl $ \case
  ECaseOf s arms
    | Just (before, (EBinder (EVar "_"), ECaseOf s' inner)) <- unsnoc arms, s == s' -> ECaseOf s (before <> inner)
  e -> e

-- | The variables a case scrutinizes, when it is one variable or a tuple of them.
scrutVars :: Erl -> Maybe [Text]
scrutVars = \case
  EVar x | x /= "_" -> Just [x]
  ETupleLiteral es@(_ : _ : _) -> traverse (\case EVar x | x /= "_" -> Just x; _ -> Nothing) es
  _ -> Nothing

-- | The pattern of an arm for each of @n@ scrutinees.
patternParts :: Int -> Erl -> Maybe [Erl]
patternParts n = \case
  EVar "_" -> Just (replicate n (EVar "_"))
  p | n == 1 -> Just [p]
  ETupleLiteral ps | length ps == n -> Just ps
  _ -> Nothing

-- | Each variable a case scrutinizes with the part of an arm's pattern it is matched against.
caseColumns :: Erl -> Erl -> Maybe [(Text, Erl)]
caseColumns scrut pat = do
  vars <- scrutVars scrut
  zip vars <$> patternParts (length vars) pat

mentions :: Text -> Erl -> Bool
mentions x = everything (||) (== EVar x)

isCallOf :: Text -> Erl -> Bool
isCallOf v = \case
  EApp _ (EVar v') _ -> v == v'
  _ -> False

-- | Small enough to be copied, and binding nothing.
isTiny :: Erl -> Bool
isTiny = (<= 12) . everything (+) size
  where
    size = \case
      ECaseOf {} -> 1000
      EFunFull {} -> 1000
      ELet {} -> 1000
      EBlock {} -> 1000
      EBind {} -> 1000
      EMaybe {} -> 1000
      _ -> 1 :: Int

-- | In a function @v@ whose body is a case on variables, a call of @v@ made inside an arm whose pattern already
-- decides which arm of the body is taken is replaced by that arm, if it is tiny.
resolveKnownCalls :: Text -> Erl -> Erl -> Erl
resolveKnownCalls v body = case body of
  ECaseOf scrut arms | Just names <- scrutVars scrut -> everywhereOnErl $ \case
    ECaseOf s outer ->
      ECaseOf s [(b, replaceCalls names arms (fromMaybe [] (caseColumns s pat)) rhs) | (b@(EBinder pat), rhs) <- outer]
    e -> e
  _ -> id
  where
    replaceCalls _ _ [] rhs = rhs
    replaceCalls names arms facts rhs =
      everywhereOnErl (\e -> if isCallOf v e then fromMaybe e (resolve names arms facts) else e) rhs

    -- The first arm the known patterns don't rule out, if it is certain to match and binds nothing.
    resolve _ [] _ = Nothing
    resolve names ((EBinder p, rhs) : rest) facts = do
      let p' = dropUnusedIn rhs p
      ps <- patternParts (length names) p'
      let rels = [maybe Unknown (`relate` q) (lookup x facts) | (x, q) <- zip names ps]
      if Disjoint `elem` rels
        then resolve names rest facts
        else if all (== Implied) rels && everything (&&) (\case EVar x -> x == "_"; _ -> True) p' && isTiny rhs
          then Just rhs
          else Nothing

data Relation = Implied | Disjoint | Unknown deriving (Eq)

-- | Whether a value matching the pattern @known@ always, never, or perhaps matches the pattern @p@.
relate :: Erl -> Erl -> Relation
relate known p = case (known, p) of
  (_, EVar "_") -> Implied
  (EBind _ k, _) -> relate k p
  (ETupleLiteral ks, ETupleLiteral ps)
    | length ks /= length ps -> Disjoint
    | otherwise ->
        let rels = zipWith relate ks ps
         in if Disjoint `elem` rels then Disjoint else if all (== Implied) rels then Implied else Unknown
  (EAtomLiteral a, EAtomLiteral b) -> if a == b then Implied else Disjoint
  (ETupleLiteral _, EAtomLiteral _) -> Disjoint
  (EAtomLiteral _, ETupleLiteral _) -> Disjoint
  (ENumericLiteral a, ENumericLiteral b) -> if a == b then Implied else Disjoint
  (EStringLiteral a, EStringLiteral b) -> if a == b then Implied else Disjoint
  _ -> Unknown

-- | A literal, a variable, or a tuple of them: evaluating it does nothing.
isValue :: Erl -> Bool
isValue = \case
  EVar _ -> True
  EAtomLiteral _ -> True
  ENumericLiteral _ -> True
  EStringLiteral _ -> True
  ECharLiteral _ -> True
  ETupleLiteral es -> all isValue es
  _ -> False

-- | The name the code generator gives a scrutinee, which a case that dropped its last use leaves bound.
dropUnusedScrutinees :: Erl -> Erl
dropUnusedScrutinees = everywhereOnErl $ \case
  ELet (EBind (EVar v) e) rest | dead v e (mentions v rest) -> rest
  EMaybe kind steps final -> EMaybe kind (go steps final) final
  e -> e
  where
    dead v e used = "CaseOf@" `T.isPrefixOf` v && isValue e && not used
    go [] _ = []
    go (step@(Nothing, EBind (EVar v) e) : rest) final
      | dead v e (mentions v final || any (\(p, x) -> maybe False (mentions v) p || mentions v x) rest) = go rest final
      | otherwise = step : go rest final
    go (step : rest) final = step : go rest final
