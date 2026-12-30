{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module Render.Syntax.AbstractLN where

import qualified Data.Set as Set
import GCL.Common (Free (freeVarsT))
import Render.Element
import Render.Syntax.Common.BuiltInOp ()
import Render.Types
import Syntax.AbstractLN
import Syntax.AbstractLN.Scope (openCaseBranch, openLam, openQuant, openTForall, renameBinders)
import Syntax.Common.BuiltInOp

-- | Literals
instance Render Lit where
  render (Num i) = render (show i)
  render (Bol b) = render (show b)
  render (Chr c) = render (show c)
  render (Op op) = render op

-- | Expressions
instance Render (Expr ()) where
  renderPrec _ (Lit lit _ _) = render lit
  renderPrec _ (Var var' _ _) = render var'
  renderPrec ctx (Chain chain _) = case chain of
    Pure e _ -> renderPrec ctx e
    More _ op _ _ -> parensIf ctx (Just op) (render chain)
  renderPrec _ (App (App (Lit (Op ArrIdx) _ _) left _ _) right _ _) =
    renderIndexBase left <> "[" <> render right <> "]"
    where
      renderIndexBase :: Expr () -> Inlines
      renderIndexBase expr = case expr of
        Var {} -> render expr
        App (App (Lit (Op ArrIdx) _ _) _ _ _) _ _ _ -> render expr
        _ -> parensE (render expr)
  renderPrec _ (App (App (Lit (Op Pr) _ _) left _ _) right _ _) =
    parensE ((render left <> ",") <+> render right)
  renderPrec ctx (App expr@(App (Lit (Op op) _ _) left _ _) right _ _) = case classify op of
    (fixity, _)
      | fixity `elem` [Infix, InfixL, InfixR] ->
          parensIf ctx (Just op) $
            renderPrec (HOLEOp op) left
              <+> render op
              <+> renderPrec (OpHOLE op) right
    _ ->
      parensIf ctx Nothing $
        renderPrec HOLEApp expr <+> renderPrec AppHOLE right
  renderPrec ctx (App (Lit (Op op) _ _) operand _ _) = case classify op of
    (Prefix, _) -> parensIf ctx (Just op) $ render op <+> renderPrec (OpHOLE op) operand
    (Postfix, _) -> parensIf ctx (Just op) $ renderPrec (HOLEOp op) operand <+> render op
    _ -> error "erroneous syntax given to render"
  renderPrec ctx (App f e _ _) =
    -- should only be normal applications
    parensIf ctx Nothing $ renderPrec HOLEApp f <+> renderPrec AppHOLE e
  renderPrec ctx (Lam name _ expr range) =
    case ctx of
      NoContext -> body
      _ -> parensE body
    where
      -- ChAoS(Pretty): Rename to arg(X) to prevent weird rendering,
      -- this is caused by either having wildcard parameter or Case
      -- expression which desugars from function pattern. This is known
      -- to be a faulty result by syntax conversion.
      preferredName
        | name == "_" || name == "" = "arg"
        | otherwise = name
      avoid = Set.toList (freeVarsT expr)
      (binder, _, opened) = openLam avoid (Lam preferredName () expr range)
      body = "λ" <+> render binder <+> "→" <+> render opened
  renderPrec _ expr@(Quant {}) =
    "⟨"
      <+> renderQOp op
      <+> horzE (map (render . fst) xs)
      <+> ":"
      <+> render r
      <+> ":"
      <+> render t
      <+> "⟩"
    where
      (opExpr, xs, r, t) = openQuant [] expr

      op = case opExpr of
        Lit op' _ _ -> op'
        _ -> error "Not a supported quantifier operator"

      -- ChAoS(Render): Incorrect symbol for Mul?
      renderQOp (Op Conj) = "∀"
      renderQOp (Op Disj) = "∃"
      renderQOp (Op Add) = "Σ"
      renderQOp (Op Mul) = "Π"
      renderQOp (Op op') = render op'
      renderQOp op' = render op'
  renderPrec ctx (Case expr cases _) =
    case ctx of
      NoContext -> body
      _ -> parensE body
    where
      body = vertE (header : map renderBranch cases)
      header = "case" <+> render expr <+> "of"

      renderBranch branch@(pat, _) =
        let (binders, rhs) = openCaseBranch [] branch
            pat' = renameBinders binders pat
         in "  " <> (render pat' <+> "->" <+> render rhs)
  renderPrec _ (EHole hole _) = render hole

instance Render (Chain ()) where
  render (Pure expr _) = render expr
  render (More chain op right _) =
    renderedLeft <+> render op <+> renderOperand (OpHOLE op) right
    where
      renderedLeft = case chain of
        -- The first operand needs the current operator's precedence.
        Pure left _ -> renderOperand (HOLEOp op) left
        -- A More on the left extends the same flat chain, as in a < b <= c.
        More {} -> render chain

      -- A chain with no operators is transparent to precedence.
      renderOperand ctx (Chain (Pure expr _) _) = renderOperand ctx expr
      -- Preserve a nested chain as a separate operand, as in a = (b = c).
      renderOperand _ expr@(Chain (More {}) _) = parensE (render expr)
      renderOperand ctx expr = renderPrec ctx expr

instance Render Hole where
  render (Hole text num _) = "{!" <> textE text <> "!}" <> subscriptNumber num
    where
      -- Transform number to its subscript form by convert it to ascii value then adds to
      -- the unicode subscript number section.
      subscriptNumber :: Int -> Inlines
      subscriptNumber = render . map digitToSubscript . show

      digitToSubscript :: Char -> Char
      digitToSubscript '0' = '₀'
      digitToSubscript '1' = '₁'
      digitToSubscript '2' = '₂'
      digitToSubscript '3' = '₃'
      digitToSubscript '4' = '₄'
      digitToSubscript '5' = '₅'
      digitToSubscript '6' = '₆'
      digitToSubscript '7' = '₇'
      digitToSubscript '8' = '₈'
      digitToSubscript '9' = '₉'
      digitToSubscript c = c

instance Render Pattern where
  renderPrec _ (PattBinder binder _) = render binder
  renderPrec _ (PattWildcard _) = "_"
  renderPrec _ (PattConstructor (Left (Op Pr)) _ [left, right]) =
    parensE $ (render left <> ",") <+> render right
  renderPrec ctx (PattConstructor ctor _ args) = case (ctx, ctor) of
    (NoContext, _) -> body
    (_, Left _) -> body
    (_, Right _) -> parensE body
    where
      renderedCtor = either render render ctor
      body = renderedCtor <+> horzE (map (renderPrec AppHOLE) args)

instance Render Pragma where
  render (Proof proof proofText) =
    vertE ["{-", textE proof, "---", textE proofText, "-}"]

-- | Type

-- ChAoS(Render): BName should be processed with Scope into FName before rendering.
instance Render Var where
  render (FName name) = render name
  render (BName _) = error "Unconverted bound variable"

instance Render TBuiltIn where
  render TInt = "Int"
  render TBool = "Bool"
  render TChar = "Char"
  -- ChAoS(Render): failsafe fallback solutions
  render TArray = "[]"
  render TArrow = "(->)"
  render TPair = "(,)"

instance Render Type where
  renderPrec _ (TLit builtIn _) = render builtIn
  renderPrec _ (TVar var' _) = render var'
  renderPrec _ (TApp (TLit TArray _) ty _) = "[" <> render ty <> "]"
  renderPrec ctx (TApp (TApp (TLit TArrow _) fTy _) eTy _) =
    case ctx of
      NoContext -> body
      _ -> parensE body
    where
      fTyBody = render fTy
      fTyBody' = case fTy of
        TApp (TApp (TLit TArrow _) _ _) _ _ -> parensE fTyBody
        TForall {} -> parensE fTyBody
        _ -> fTyBody
      body = fTyBody' <+> "->" <+> render eTy
  renderPrec _ (TApp (TApp (TLit TPair _) fTy _) eTy _) =
    parensE ((render fTy <> ",") <+> render eTy)
  renderPrec ctx (TApp lTy rTy _) =
    parensIf ctx Nothing $ renderPrec HOLEApp lTy <+> renderPrec AppHOLE rTy
  renderPrec ctx ty@(TForall {}) =
    case ctx of
      NoContext -> body
      _ -> parensE body
    where
      body = case openTForall [] ty of
        ([], ty') -> render ty'
        (binders, ty') -> ("∀" <+> horzE (map render binders)) <> "." <+> render ty'
  renderPrec _ TType = "*"

------------------------------------------------

-- | The second argument: Nothing means the op at-issue is application.
parensIf :: PrecContext -> Maybe Op -> Inlines -> Inlines
parensIf pc mop = case isomerismOfContextAndCurrentOp pc mop of
  Nothing ->
    let conditionOfOmittingParens = case mop of
          Just Neg -> commonParenOmittingCondition
          -- negation is treated differently from other unary operators:
          -- others, e.g., minus: "a * (- b)", but negation: "a && ~b" doesn't need parentheses
          _ -> case classify' mop of
            Prefix -> case pc of
              AppHOLE -> False
              OpHOLE _ -> False
              _ -> precOfPC pc >= precOf' mop
            Postfix ->
              commonParenOmittingCondition
                || precOfPC pc == precOf' mop
            _ ->
              commonParenOmittingCondition
                || (sameOpSym' pc mop && isAssocOp' mop)
     in if conditionOfOmittingParens
          then id
          else parensE
  Just Cis ->
    -- e.g., In "a -> (b -> c)", "(a - b) - c", parentheses can be omitted.
    if commonParenOmittingCondition || sameOpSym' pc mop
      then id
      else parensE
  Just Trans ->
    -- e.g., In "a - (b - c)", the parentheses shouldn't be omitted;
    --  but in "a * (b * c)", since "*" is associative, the parentheses can be omitted.
    if commonParenOmittingCondition
      || ( sameOpSym' pc mop
             && isAssocOp' mop
         )
      then id
      else parensE
  where
    commonParenOmittingCondition =
      precOfPC pc > precOf' mop
        || (isChainPC pc && isChainOp' mop)

    isChainPC :: PrecContext -> Bool
    isChainPC pc' = case pc' of
      NoContext -> False
      AppHOLE -> False
      HOLEApp -> False
      OpHOLE op -> isChainOp' (Just op)
      HOLEOp op -> isChainOp' (Just op)

    isChainOp' :: Maybe Op -> Bool
    isChainOp' = maybe False isChainOp

    -- In this scope, every "Nothing" case of "Maybe Op" means application.
    sameOpSym' :: PrecContext -> Maybe Op -> Bool
    sameOpSym' pc' Nothing = case pc' of
      AppHOLE -> True
      HOLEApp -> True
      _ -> False
    sameOpSym' pc' (Just op) = case pc' of
      OpHOLE pcop -> pcop == op
      HOLEOp pcop -> pcop == op
      _ -> False

    isAssocOp' :: Maybe Op -> Bool
    isAssocOp' = maybe False isAssocOp

    precOf' :: Maybe Op -> Int
    precOf' Nothing = initOrderIndex - 1
    precOf' (Just op) = precOf op

    precOfPC :: PrecContext -> Int
    precOfPC pc' = case pc' of
      NoContext -> 99999
      AppHOLE -> precOf' Nothing
      HOLEApp -> precOf' Nothing
      OpHOLE op -> precOf op
      HOLEOp op -> precOf op

data Isomerism = Cis | Trans deriving (Show) -- taking the concept from chemistry

-- | The Nothing in the second argument means application.
-- Recalling that application is left associative "a b c" == "(a b) c"
isomerismOfContextAndCurrentOp :: PrecContext -> Maybe Op -> Maybe Isomerism
isomerismOfContextAndCurrentOp pc mop = case pc of
  NoContext -> Nothing
  AppHOLE -> case classify' mop of
    InfixL -> Just Trans -- a - {b - c}   ==> a - (b - c)
    InfixR -> Just Cis -- a -> {b -> c} ==> a -> b -> c
    _ -> Nothing
  HOLEApp -> case classify' mop of
    InfixL -> Just Cis -- {a - b} - c   ==> a - b - c
    InfixR -> Just Trans -- {a -> b} -> c ==> (a -> b) -> c
    _ -> Nothing
  OpHOLE _ -> isomerismOfContextAndCurrentOp AppHOLE mop
  HOLEOp _ -> isomerismOfContextAndCurrentOp HOLEApp mop

classify' :: Maybe Op -> Fixity
classify' Nothing = InfixL
classify' (Just op) = fst $ classify op
