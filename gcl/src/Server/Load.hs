{-# LANGUAGE OverloadedStrings #-}

module Server.Load where

import Data.Bifunctor (first)
import qualified Data.IntMap as IntMap
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import Error (Error (..))
import GCL.Dependency (evalDependencyResolution)
import GCL.Range (Range, posCol, posLine, rangeEnd, rangeStart)
import GCL.Type2.ToTyped (runToTyped)
import qualified GCL.WP as WP
import GCL.WP.Types (PO (..))
import Server.GoToDefn (collectLocationLinks)
import Server.Highlighting (collectHighlighting)
import Server.Hover (collectHoverInfo)
import Server.Monad (FileState (..), HoleKind (..), PendingEdit (..), ServerM, emptyFileStateWithErrors, getPendingEdit, logText, logTextLn, readSourceAndVersion, sendEditTextsWithVersion, sendWindowInfoMessage, setPendingEdit)
import Server.Notification.Update (setAndSendFileState, setAndSendFileStateWithRefresh)
import Server.OrigCoord (convertError, prepareEdits)
import Server.Reduce (collectDefinitions)
import Server.Util (evalSMTProofs)
import qualified Syntax.Abstract.Types as A
import qualified Syntax.Concrete.Instances.ToAbstract as C
import Syntax.Concrete.Types (GdCmd (..), SepBy (..))
import qualified Syntax.Concrete.Types as C
import qualified Syntax.Parser as Parser
import Syntax.Parser.Error (ParseError)
import qualified Syntax.Typed.Types as T

-- | Result of digging holes: (edits in original coordinates, new source after edits)
type DigResult = ([(Range, Text)], Text)

--------------------------------------------------------------------------------
-- ServerM action

load :: FilePath -> ServerM ()
load filePath = do
  maybePending <- getPendingEdit filePath
  case maybePending of
    Just _ -> do
      logTextLn "Load: pending edit exists, skipping"
      sendWindowInfoMessage "GCL: busy, please retry"
    Nothing -> do
      logText "Load: start\n"
      logText "Load: reading virtual file\n"
      maybeSource <- readSourceAndVersion filePath
      case maybeSource of
        Nothing ->
          logText "Load: cannot read virtual file\n"
        Just (source, vfsVersion) ->
          case loadAndDig filePath source of
            Left parseErr -> do
              logTextLn "Load: parse error"
              let fs = emptyFileStateWithErrors [ParseError parseErr]
              setAndSendFileState filePath (Just vfsVersion) fs
            Right (maybeDig, eitherFs) ->
              let fs = either (emptyFileStateWithErrors . pure) id eitherFs
               in case maybeDig of
                    Nothing -> do
                      logText "Load: no holes, setting file state directly\n"
                      case eitherFs of
                        Right _ -> do
                          fs' <- evalSMTProofs fs
                          logText "Load: sending refresh\n"
                          setAndSendFileStateWithRefresh filePath (Just vfsVersion) fs'
                        Left _ -> do
                          logTextLn "Load: type/struct error"
                          setAndSendFileState filePath (Just vfsVersion) fs
                    Just (edits, newSource) ->
                      case eitherFs of
                        Left err -> do
                          logTextLn "Load: holes dug but error found, not sending edit"
                          let ers = prepareEdits edits
                              convertedErr = convertError ers err
                              errFs = emptyFileStateWithErrors [convertedErr]
                          setAndSendFileState filePath (Just vfsVersion) errFs
                        Right _ -> do
                          fs' <- evalSMTProofs fs
                          logText "Load: holes dug, sending edit\n"
                          sendEditTextsWithVersion filePath vfsVersion edits
                          logText "Load: setting pending edit\n"
                          setPendingEdit
                            filePath
                            PendingEdit
                              { expectedContent = newSource,
                                pendingFileState = fs',
                                pendingLoadDocumentVersion = Just vfsVersion
                              }
      logText "Load: end\n"

--------------------------------------------------------------------------------
-- Main pipeline

-- | Full pipeline: parseAndDig → loadConcrete.
-- Outer Either: parse error (before edit decision).
-- Inner Either: type/struct error (after edit decision).
-- The DigResult and the FileState are independent — a type error does not block edits.
loadAndDig :: FilePath -> Text -> Either ParseError (Maybe DigResult, Either Error FileState)
loadAndDig filePath source = do
  (maybeDig, concrete) <- parseAndDig filePath source
  return (maybeDig, loadConcrete concrete)

-- | Pipeline from concrete AST: abstract → elaborate → sweep.
loadConcrete :: C.Program -> Either Error FileState
loadConcrete concrete@(C.Program _ _ _ _ proofs') = do
  abstract@(A.Program _ _ _ _ pragmas _) <- first ParseError $ C.runAbstractTransform concrete
  abstract' <- first TypeError $ evalDependencyResolution abstract
  (elaborated@(T.Program _ _ globalProps _ _), state) <- first TypeError $ runToTyped abstract' mempty
  (pos, specs, holes, warnings, _redexes, idCount) <- first StructError $ WP.sweep elaborated
  -- let proofs = getProofs pragmas
  let proofs = map (\(C.ProofLit proof _ _) -> proof) proofs'
  let pos' = map (\po -> po {poProofExists = poStrippedPred po `elem` proofs}) pos
  return
    FileState
      { fsErrors = [],
        fsSpecifications = specs,
        fsHoles = holes,
        fsProofObligations = pos',
        fsWarnings = warnings,
        fsIdCount = idCount,
        fsTIState = state,
        fsSemanticTokens = collectHighlighting concrete,
        fsDefinitionLinks = collectLocationLinks abstract,
        fsHoverInfos = collectHoverInfo elaborated,
        fsDefinitions = collectDefinitions elaborated,
        fsGlobalProps = globalProps
      }
  where
    getProofs :: [A.Pragma] -> [Text]
    getProofs = foldr (\(A.Proof p _) acc -> p : acc) []

-- | Parse source, and if holes are found, dig them and re-parse.
-- Returns (if holes were dug) the DigResult, and the clean concrete AST.
parseAndDig :: FilePath -> Text -> Either ParseError (Maybe DigResult, C.Program)
parseAndDig filePath source = do
  (concrete1, holes1) <- parseAndCollectHoles filePath source
  case holes1 of
    [] -> Right (Nothing, concrete1)
    _ -> do
      let (edits, newSource) = replaceHoles source holes1
      (concrete2, holes2) <- parseAndCollectHoles filePath newSource
      case holes2 of
        [] -> Right (Just (edits, newSource), concrete2)
        _ -> error "unexpected holes after digging"
  where
    parseAndCollectHoles fp src =
      case Parser.scanAndParse Parser.program fp src of
        Left err -> Left err
        Right concrete -> Right (concrete, collectHole concrete)
    replaceHoles src holeList = (edits, applyEdits src edits)
      where
        edits = digEdits (eolOf src) holeList

--------------------------------------------------------------------------------
-- Hole digging

-- | Hole-digging edits, using the supplied EOL (LF or CRLF) for generated text.
digEdits :: Text -> [(HoleKind, Range)] -> [(Range, Text)]
digEdits eol holes =
  map (\(kind, range) -> (range, diggedText eol kind range)) holes

-- | The source's first line ending, defaulting to LF when there is no newline.
eolOf :: Text -> Text
eolOf source
  | not (Text.null rest) && "\r" `Text.isSuffixOf` firstLine = "\r\n"
  | otherwise = "\n"
  where
    (firstLine, rest) = Text.breakOn "\n" source

-- | Replacement text for a hole, using the supplied EOL (LF or CRLF).
diggedText :: Text -> HoleKind -> Range -> Text
diggedText eol StmtHole range = Text.intercalate eol ["[!", ind, ind <> "!]"]
  where
    ind = Text.replicate (posCol (rangeStart range) - 1) " "
diggedText _ ExprHole _ = "{! !}"

-- | Apply a list of non-overlapping edits to source text.
-- Edits must not overlap. They are applied using positions in the original source,
-- processed from first to last.
applyEdits :: Text -> [(Range, Text)] -> Text
applyEdits source edits =
  let ls = Text.split (== '\n') source
      lineStarts = IntMap.fromList $ zip [1 ..] $ scanl (\off l -> off + Text.length l + 1) 0 ls
      toOffset pos = IntMap.findWithDefault 0 (posLine pos) lineStarts + (posCol pos - 1)
      sorted = sortBy (comparing (rangeStart . fst)) edits
      go pos [] = Text.drop pos source
      go pos ((range, replacement) : rest) =
        let s = toOffset (rangeStart range)
            e = toOffset (rangeEnd range)
         in Text.take (s - pos) (Text.drop pos source)
              <> replacement
              <> go e rest
   in go 0 sorted

--------------------------------------------------------------------------------
-- Collecting holes from concrete syntax

class CollectHole a where
  collectHole :: a -> [(HoleKind, Range)]

instance (CollectHole a) => CollectHole [a] where
  collectHole = concatMap collectHole

instance (CollectHole a) => CollectHole (Maybe a) where
  collectHole (Just a) = collectHole a
  collectHole Nothing = mempty

instance (CollectHole a, CollectHole b) => CollectHole (Either a b) where
  collectHole = either collectHole collectHole

instance (CollectHole a) => CollectHole (SepBy s a) where
  collectHole (Head c) = collectHole c
  collectHole (Delim c _ cs) = collectHole c <> collectHole cs

instance CollectHole C.Program where
  collectHole (C.Program defns decls stmts _pragmas _proofs) = collectHole defns <> collectHole decls <> collectHole stmts

instance CollectHole C.DefinitionBlock where
  collectHole (C.DefinitionBlock _ defs _) = collectHole defs

instance CollectHole C.Declaration where
  collectHole (C.ConstDecl _ decl) = collectHole decl
  collectHole (C.VarDecl _ decl) = collectHole decl

instance CollectHole C.DeclType where
  collectHole (C.DeclType base prop) = collectHole base <> collectHole prop

instance CollectHole C.DeclBase where
  collectHole (C.DeclBase _ _ ty) = collectHole ty

instance CollectHole C.DeclProp where
  collectHole (C.DeclProp _ expr _) = collectHole expr

instance CollectHole C.Definition where
  collectHole (C.TypeDefn _ _ _ _ ctors) = collectHole ctors
  collectHole (C.ValDefnSig base) = collectHole base
  collectHole (C.ValDefn _ _ _ expr) = collectHole expr

instance CollectHole C.TypeDefnCtor where
  collectHole (C.TypeDefnCtor _ tys) = collectHole tys

-- | The endpoints of array intervals are the only expressions inside types.
instance CollectHole C.Type where
  collectHole (C.TParen _ ty _) = collectHole ty
  collectHole (C.TBase {}) = mempty
  collectHole (C.TArray _ interval _ ty) = collectHole interval <> collectHole ty
  collectHole (C.TOp {}) = mempty
  collectHole (C.TData {}) = mempty
  collectHole (C.TApp a b) = collectHole a <> collectHole b
  collectHole (C.TMetaVar {}) = mempty

instance CollectHole C.Interval where
  collectHole (C.Interval opening _ closing) = collectHole opening <> collectHole closing

instance CollectHole C.EndpointOpen where
  collectHole (C.IncludingOpening _ expr) = collectHole expr
  collectHole (C.ExcludingOpening _ expr) = collectHole expr

instance CollectHole C.EndpointClose where
  collectHole (C.IncludingClosing expr _) = collectHole expr
  collectHole (C.ExcludingClosing expr _) = collectHole expr

instance CollectHole C.Stmt where
  collectHole (C.Skip {}) = mempty
  collectHole (C.Abort {}) = mempty
  collectHole (C.Assign lhs _ exprs) = foldMap (either (const []) collectHole) lhs <> collectHole exprs
  collectHole (C.AAssign _ _ a _ _ b) = collectHole a <> collectHole b
  collectHole (C.Assert _ a _) = collectHole a
  collectHole (C.LoopInvariant _ a _ _ _ b _) = collectHole a <> collectHole b
  collectHole (C.Do _ ss _) = collectHole ss
  collectHole (C.If _ ss _) = collectHole ss
  collectHole (C.SpecQM range) = [(StmtHole, range)]
  collectHole (C.Spec {}) = mempty
  collectHole (C.Alloc _ _ _ _ es _) = collectHole es
  collectHole (C.HLookup _ _ _ a) = collectHole a
  collectHole (C.HMutate _ a _ b) = collectHole a <> collectHole b
  collectHole (C.Dispose _ a) = collectHole a
  collectHole (C.Block _ program _) = collectHole program

instance CollectHole C.GdCmd where
  collectHole (GdCmd expr _ stmts) = collectHole expr <> collectHole stmts

instance CollectHole C.Expr where
  collectHole (C.Paren _ expr _) = collectHole expr
  collectHole (C.Lit {}) = mempty
  collectHole (C.Var {}) = mempty
  collectHole (C.Const {}) = mempty
  collectHole (C.Op {}) = mempty
  collectHole (C.Chain chain) = collectHole chain
  collectHole (C.Arr a _ b _) = collectHole a <> collectHole b
  collectHole (C.App a b) = collectHole a <> collectHole b
  collectHole (C.Quant _ _ _ _ a _ b _) = collectHole a <> collectHole b
  collectHole (C.Case _ a _ clauses) = collectHole a <> collectHole clauses
  collectHole (C.EHole hole) = collectHole hole

instance CollectHole C.CaseClause where
  collectHole (C.CaseClause _ _ expr) = collectHole expr

instance CollectHole C.Chain where
  collectHole (C.Pure expr) = collectHole expr
  collectHole (C.More c _ expr) = collectHole c <> collectHole expr

instance CollectHole C.Hole where
  collectHole (C.HoleQM range) = [(ExprHole, range)]
  collectHole _ = mempty
