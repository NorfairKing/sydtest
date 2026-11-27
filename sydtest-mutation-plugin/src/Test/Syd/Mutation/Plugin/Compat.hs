{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The typechecked-syntax constructors whose shape differs between the GHC
-- versions the plugin builds with, behind one interface, so the rest of the
-- plugin is written once.
--
-- GHC 9.14 changed, at 'GhcTc':
--
-- * 'WrapExpr' carries the 'HsWrapper' and the expression directly instead of
--   an 'HsWrap';
-- * a 'Match' has no annotations ('NoExtField') and its patterns are located;
-- * a 'GRHSs' holds a non-empty list of right-hand sides;
-- * an 'HsLam' carries an 'EpAnnLam' instead of a list of annotations;
-- * the 'HsInteger' literal that only the typechecker builds lives under
--   'XLit';
-- * 'HsRecFields' has an extension field;
-- * binding groups ('LHsBinds') are lists rather than bags, which the plugin
--   only ever traverses;
-- * 'isEvVar' is named 'isEvId'.
module Test.Syd.Mutation.Plugin.Compat
  ( pattern WrapTc,
    pattern HsIntegerTc,
    pattern HsRecFieldsTc,
    mkGRHSsTc,
    mkMatchTc,
    mkLamTc,
    isEvVar,
  )
where

import GHC
import GHC.Core.TyCo.Rep (Type)
import GHC.Tc.Types.Evidence (HsWrapper)
import GHC.Types.SourceText (SourceText)
#if MIN_VERSION_ghc(9,14,0)
import Data.List.NonEmpty (NonEmpty (..))
import GHC.Core.Predicate (isEvId)
import GHC.Types.Var (Var)
import GHC.Hs.Lit (HsLitTc (..))
#else
import GHC.Core.Predicate (isEvVar)
#endif

-- | A typechecker wrapper around an expression, as 'XExpr' holds it.
pattern WrapTc :: HsWrapper -> HsExpr GhcTc -> XXExprGhcTc
#if MIN_VERSION_ghc(9,14,0)
pattern WrapTc w e = WrapExpr w e
{-# COMPLETE WrapTc, ExpandedThingTc, ConLikeTc, HsTick, HsBinTick, HsRecSelTc #-}
#else
pattern WrapTc w e = WrapExpr (HsWrap w e)
{-# COMPLETE WrapTc, ExpandedThingTc, ConLikeTc, HsTick, HsBinTick #-}
#endif

-- | A record's fields and its @..@, if any.
pattern HsRecFieldsTc :: [LHsRecField GhcTc arg] -> Maybe (XRec GhcTc RecFieldsDotDot) -> HsRecFields GhcTc arg
#if MIN_VERSION_ghc(9,14,0)
pattern HsRecFieldsTc flds md <- HsRecFields _ flds md
  where
    HsRecFieldsTc flds md = HsRecFields NoExtField flds md
#else
pattern HsRecFieldsTc flds md = HsRecFields flds md
#endif
{-# COMPLETE HsRecFieldsTc #-}

-- | The integer literal a desugared @fromInteger@ witness applies.
pattern HsIntegerTc :: SourceText -> Integer -> Type -> HsLit GhcTc
#if MIN_VERSION_ghc(9,14,0)
pattern HsIntegerTc src n ty = XLit (HsInteger src n ty)
#else
pattern HsIntegerTc src n ty = HsInteger src n ty
#endif

-- | Right-hand sides with a single unguarded body and no local bindings.
mkGRHSsTc :: LHsExpr GhcTc -> GRHSs GhcTc (LHsExpr GhcTc)
mkGRHSsTc body =
#if MIN_VERSION_ghc(9,14,0)
  GRHSs emptyComments (noLocA (GRHS noAnn [] body) :| []) (EmptyLocalBinds NoExtField)
#else
  GRHSs emptyComments [noLocA (GRHS noAnn [] body)] (EmptyLocalBinds NoExtField)
#endif

-- | A match of the given patterns, in a generated context.
mkMatchTc ::
  HsMatchContext (LIdP (NoGhcTc GhcTc)) ->
  [LPat GhcTc] ->
  GRHSs GhcTc (LHsExpr GhcTc) ->
  LMatch GhcTc (LHsExpr GhcTc)
mkMatchTc ctxt pats grhss =
#if MIN_VERSION_ghc(9,14,0)
  noLocA (Match NoExtField ctxt (L noAnn pats) grhss)
#else
  noLocA (Match [] ctxt pats grhss)
#endif

-- | A single-alternative lambda over the given match group.
mkLamTc :: MatchGroup GhcTc (LHsExpr GhcTc) -> LHsExpr GhcTc
mkLamTc mg =
#if MIN_VERSION_ghc(9,14,0)
  noLocA (HsLam noAnn LamSingle mg)
#else
  noLocA (HsLam [] LamSingle mg)
#endif

#if MIN_VERSION_ghc(9,14,0)
-- | Whether a variable is evidence: a dictionary or a coercion.
isEvVar :: Var -> Bool
isEvVar = isEvId
#endif
