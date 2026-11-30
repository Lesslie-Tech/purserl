-- |
-- Type definitions for psc-ide

{-# language NoGeneralizedNewtypeDeriving #-}

module Language.PureScript.Ide.Types where

import Protolude hiding (moduleName)

import Control.Concurrent.STM (TVar)
import Control.Monad.Fail (fail)
import Language.PureScript.Json (ToJSON, FromJSON, (.=))
import Language.PureScript.Json qualified as Aeson
import Data.IORef (IORef)
import Data.Time.Clock (UTCTime)
import Data.Map.Lazy qualified as M
import Language.PureScript qualified as P
import Language.PureScript.Errors.JSON qualified as P
import Language.PureScript.Ide.Filter.Declaration (DeclarationType(..))

type ModuleIdent = Text
type ModuleMap a = Map P.ModuleName a

data IdeDeclaration
  = IdeDeclValue IdeValue
  | IdeDeclType IdeType
  | IdeDeclTypeSynonym IdeTypeSynonym
  | IdeDeclDataConstructor IdeDataConstructor
  | IdeDeclTypeClass IdeTypeClass
  | IdeDeclValueOperator IdeValueOperator
  | IdeDeclTypeOperator IdeTypeOperator
  | IdeDeclModule P.ModuleName
  deriving (Show, Eq, Ord)

data IdeValue = IdeValue
  { ideValueIdent :: P.Ident
  , ideValueType :: P.SourceType
  } deriving (Show, Eq, Ord)

data IdeType = IdeType
 { ideTypeName :: P.ProperName 'P.TypeName
 , ideTypeKind :: P.SourceType
 , ideTypeDtors :: [(P.ProperName 'P.ConstructorName, P.SourceType)]
 } deriving (Show, Eq, Ord)

data IdeTypeSynonym = IdeTypeSynonym
  { ideSynonymName :: P.ProperName 'P.TypeName
  , ideSynonymType :: P.SourceType
  , ideSynonymKind :: P.SourceType
  } deriving (Show, Eq, Ord)

data IdeDataConstructor = IdeDataConstructor
  { ideDtorName :: P.ProperName 'P.ConstructorName
  , ideDtorTypeName :: P.ProperName 'P.TypeName
  , ideDtorType :: P.SourceType
  } deriving (Show, Eq, Ord)

data IdeTypeClass = IdeTypeClass
  { ideTCName :: P.ProperName 'P.ClassName
  , ideTCKind :: P.SourceType
  , ideTCInstances :: [IdeInstance]
  } deriving (Show, Eq, Ord)

data IdeInstance = IdeInstance
  { ideInstanceModule :: P.ModuleName
  , ideInstanceName :: P.Ident
  , ideInstanceTypes :: [P.SourceType]
  , ideInstanceConstraints :: Maybe [P.SourceConstraint]
  } deriving (Show, Eq, Ord)

data IdeValueOperator = IdeValueOperator
  { ideValueOpName :: P.OpName 'P.ValueOpName
  , ideValueOpAlias :: P.Qualified (Either P.Ident (P.ProperName 'P.ConstructorName))
  , ideValueOpPrecedence :: P.Precedence
  , ideValueOpAssociativity :: P.Associativity
  , ideValueOpType :: Maybe P.SourceType
  } deriving (Show, Eq, Ord)

data IdeTypeOperator = IdeTypeOperator
  { ideTypeOpName :: P.OpName 'P.TypeOpName
  , ideTypeOpAlias :: P.Qualified (P.ProperName 'P.TypeName)
  , ideTypeOpPrecedence :: P.Precedence
  , ideTypeOpAssociativity :: P.Associativity
  , ideTypeOpKind :: Maybe P.SourceType
  } deriving (Show, Eq, Ord)

asValue :: IdeDeclaration -> Maybe IdeValue
asValue (IdeDeclValue x) = Just x
asValue _ = Nothing

asType :: IdeDeclaration -> Maybe IdeType
asType (IdeDeclType x) = Just x
asType _ = Nothing

asTypeSynonym :: IdeDeclaration -> Maybe IdeTypeSynonym
asTypeSynonym (IdeDeclTypeSynonym x) = Just x
asTypeSynonym _ = Nothing

asDataConstructor :: IdeDeclaration -> Maybe IdeDataConstructor
asDataConstructor (IdeDeclDataConstructor x) = Just x
asDataConstructor _ = Nothing

asTypeClass :: IdeDeclaration -> Maybe IdeTypeClass
asTypeClass (IdeDeclTypeClass x) = Just x
asTypeClass _ = Nothing

asValueOperator :: IdeDeclaration -> Maybe IdeValueOperator
asValueOperator (IdeDeclValueOperator x) = Just x
asValueOperator _ = Nothing

asTypeOperator :: IdeDeclaration -> Maybe IdeTypeOperator
asTypeOperator (IdeDeclTypeOperator x) = Just x
asTypeOperator _ = Nothing

isModuleDecl :: IdeDeclaration -> Bool
isModuleDecl (IdeDeclModule _) = True
isModuleDecl _ = False


data IdeDeclarationAnn = IdeDeclarationAnn
  { idaAnnotation :: Annotation
  , idaDeclaration :: IdeDeclaration
  } deriving (Show, Eq, Ord)

data Annotation
  = Annotation
  { annLocation :: Maybe P.SourceSpan
  , annExportedFrom :: Maybe P.ModuleName
  , annTypeAnnotation :: Maybe P.SourceType
  , annDocumentation :: Maybe Text
  } deriving (Show, Eq, Ord)


emptyAnn :: Annotation
emptyAnn = Annotation Nothing Nothing Nothing Nothing

type DefinitionSites a = Map IdeNamespaced a
type TypeAnnotations = Map P.Ident P.SourceType
newtype AstData a = AstData (ModuleMap (DefinitionSites a, TypeAnnotations))
  -- ^ SourceSpans for the definition sites of values and types as well as type
  -- annotations found in a module
  deriving (Show, Eq, Ord, Functor, Foldable)

data IdeLogLevel = LogDebug | LogPerf | LogAll | LogDefault | LogNone
  deriving (Show, Eq)

data IdeConfiguration =
  IdeConfiguration
  { confOutputPath :: FilePath
  , confLogLevel :: IdeLogLevel
  , confGlobs :: [FilePath]
  , confGlobsFromFile :: Maybe FilePath
  , confGlobsExclude :: [FilePath]
  }

data IdeEnvironment =
  IdeEnvironment
  { ideStateVar :: TVar IdeState
  , ideConfiguration :: IdeConfiguration
  , ideCacheDbTimestamp :: IORef (Maybe UTCTime)
  }

type Ide m = (MonadIO m, MonadReader IdeEnvironment m)

data IdeState = IdeState
  { ideFileState :: IdeFileState
  , ideVolatileState :: IdeVolatileState
  } deriving (Show)

emptyIdeState :: IdeState
emptyIdeState = IdeState emptyFileState emptyVolatileState

emptyFileState :: IdeFileState
emptyFileState = IdeFileState M.empty M.empty

emptyVolatileState :: IdeVolatileState
emptyVolatileState = IdeVolatileState (AstData M.empty) M.empty Nothing


-- | @IdeFileState@ holds data that corresponds 1-to-1 to an entity on the
-- filesystem. Externs correspond to the ExternsFiles the compiler emits into
-- the output folder, and modules are parsed ASTs from source files. This means,
-- that we can update single modules or ExternsFiles inside this state whenever
-- the corresponding entity changes on the file system.
data IdeFileState = IdeFileState
  { fsExterns :: ModuleMap P.ExternsFile
  , fsModules :: ModuleMap (P.Module, FilePath)
  } deriving (Show)

-- | @IdeVolatileState@ is derived from the @IdeFileState@ and needs to be
-- invalidated and refreshed carefully. It holds @AstData@, which is the data we
-- extract from the parsed ASTs, as well as the IdeDeclarations, which contain
-- lots of denormalized data, so they need to fully rebuilt whenever
-- @IdeFileState@ changes. The vsCachedRebuild field can hold a rebuild result
-- with open imports which is used to provide completions for module private
-- declarations
data IdeVolatileState = IdeVolatileState
  { vsAstData :: AstData P.SourceSpan
  , vsDeclarations :: ModuleMap [IdeDeclarationAnn]
  , vsCachedRebuild :: Maybe (P.ModuleName, P.ExternsFile)
  } deriving (Show)

newtype Match a = Match (P.ModuleName, a)
           deriving (Show, Eq, Functor)

-- | A completion as it gets sent to the editors
data Completion = Completion
  { complModule :: Text
  , complIdentifier :: Text
  , complType :: Text
  , complExpandedType :: Text
  , complLocation :: Maybe P.SourceSpan
  , complDocumentation :: Maybe Text
  , complExportedFrom :: [P.ModuleName]
  , complDeclarationType :: Maybe DeclarationType
  } deriving (Show, Eq, Ord)

instance ToJSON Completion where
  toJSON Completion {..} =
    Aeson.object
      [ "module" .= complModule
      , "identifier" .= complIdentifier
      , "type" .= complType
      , "expandedType" .= complExpandedType
      , "definedAt" .= complLocation
      , "documentation" .= complDocumentation
      , "exportedFrom" .= map P.runModuleName complExportedFrom
      , "declarationType" .= complDeclarationType
      ]

identifierFromDeclarationRef :: P.DeclarationRef -> Text
identifierFromDeclarationRef = \case
  P.TypeRef _ name _ -> P.runProperName name
  P.ValueRef _ ident -> P.runIdent ident
  P.TypeClassRef _ name -> P.runProperName name
  P.ValueOpRef _ op -> P.showOp op
  P.TypeOpRef _ op -> P.showOp op
  _ -> ""

declarationType :: IdeDeclaration -> DeclarationType
declarationType decl = case decl of
  IdeDeclValue _ -> Value
  IdeDeclType _ -> Type
  IdeDeclTypeSynonym _ -> Synonym
  IdeDeclDataConstructor _ -> DataConstructor
  IdeDeclTypeClass _ -> TypeClass
  IdeDeclValueOperator _ -> ValueOperator
  IdeDeclTypeOperator _ -> TypeOperator
  IdeDeclModule _ -> Module
data Success =
  CompletionResult [Completion]
  | TextResult Text
  | UsagesResult [P.SourceSpan]
  | MultilineTextResult [Text]
  | ImportList (P.ModuleName, [(P.ModuleName, P.ImportDeclarationType, Maybe P.ModuleName)])
  | ModuleList [ModuleIdent]
  | RebuildSuccess P.MultipleErrors
  deriving (Show)

encodeSuccess :: ToJSON a => a -> Aeson.Value
encodeSuccess res =
  Aeson.object ["resultType" .= ("success" :: Text), "result" .= res]

instance ToJSON Success where
  toJSON = \case
    CompletionResult cs -> encodeSuccess cs
    TextResult t -> encodeSuccess t
    UsagesResult ssp -> encodeSuccess ssp
    MultilineTextResult ts -> encodeSuccess ts
    ImportList (moduleName, imports) ->
      Aeson.object
        [ "resultType" .= ("success" :: Text)
        , "result" .= Aeson.object
            [ "imports" .= map encodeImport imports
            , "moduleName" .= P.runModuleName moduleName
            ]
        ]
    ModuleList modules -> encodeSuccess modules
    RebuildSuccess warnings -> encodeSuccess (P.toJSONErrors Nothing False P.Warning [] warnings)

encodeImport :: (P.ModuleName, P.ImportDeclarationType, Maybe P.ModuleName) -> Aeson.Value
encodeImport (P.runModuleName -> mn, importType, map P.runModuleName -> qualifier) = case importType of
  P.Implicit ->
    Aeson.object $
      [ "module" .= mn
      , "importType" .= ("implicit" :: Text)
      ] ++ map ("qualifier" .=) (maybeToList qualifier)
  P.Explicit refs ->
    Aeson.object $
      [ "module" .= mn
      , "importType" .= ("explicit" :: Text)
      , "identifiers" .= (identifierFromDeclarationRef <$> refs)
      ] ++ map ("qualifier" .=) (maybeToList qualifier)
  P.Hiding refs ->
    Aeson.object $
      [ "module" .= mn
      , "importType" .= ("hiding" :: Text)
      , "identifiers" .= (identifierFromDeclarationRef <$> refs)
      ] ++ map ("qualifier" .=) (maybeToList qualifier)

-- | Denotes the different namespaces a name in PureScript can reside in.
data IdeNamespace = IdeNSValue | IdeNSType | IdeNSModule
  deriving (Show, Eq, Ord)

instance FromJSON IdeNamespace where
  parseJSON = Aeson.withText "Namespace" $ \case
    "value" -> pure IdeNSValue
    "type" -> pure IdeNSType
    "module" -> pure IdeNSModule
    s -> fail ("Unknown namespace: " <> show s)

-- | A name tagged with a namespace
data IdeNamespaced = IdeNamespaced IdeNamespace Text
  deriving (Show, Eq, Ord)
