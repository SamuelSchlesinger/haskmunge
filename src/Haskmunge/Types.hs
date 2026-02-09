{-# LANGUAGE TemplateHaskell #-}
module Haskmunge.Types
  ( Project(..)
  , ModuleInfo(..)
  , DeclInfo(..)
  , DeclKind(..)
  , ImportInfo(..)
  , ExportInfo(..)
  , SourceRange(..)
  , SourceEdit(..)
  , EditPlan(..)
  , RefactorOp(..)
  , DiffLine(..)
  , ModuleName
  , DepResolution(..)
  , DepEntry(..)
  , PendingMove(..)
  , RawDecls(..)
  , QualifiedRef(..)
  , Direction(..)
  ) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Hs (LHsDecl, GhcPs)

type ModuleName = Text

data QualifiedRef = QualifiedRef
  { qrQualifier :: !(Maybe ModuleName)  -- Nothing for unqualified
  , qrName      :: !Text
  } deriving (Show, Eq, Ord)

data Direction = MoveUp | MoveDown deriving (Show, Eq)

data SourceRange = SourceRange
  { srStartLine :: !Int
  , srStartCol  :: !Int
  , srEndLine   :: !Int
  , srEndCol    :: !Int
  } deriving (Show, Eq, Ord)

data DeclKind
  = FunctionDecl
  | DataDecl
  | NewtypeDecl
  | TypeSynDecl
  | ClassDecl
  | InstanceDecl
  | TypeFamilyDecl
  | PatternSynDecl
  | ForeignDecl
  | DefaultDecl
  | OtherDecl
  deriving (Show, Eq, Ord)

data DeclInfo = DeclInfo
  { diName     :: !Text
  , diKind     :: !DeclKind
  , diRange    :: !SourceRange
  , diSigRange :: !(Maybe SourceRange)
  } deriving (Show, Eq)

data ImportInfo = ImportInfo
  { iiModuleName :: !ModuleName
  , iiQualified  :: !Bool
  , iiAlias      :: !(Maybe ModuleName)
  , iiRange      :: !SourceRange
  , iiImportList :: !(Maybe [Text])
  } deriving (Show, Eq)

data ExportInfo = ExportInfo
  { eiName  :: !Text
  , eiRange :: !SourceRange
  } deriving (Show, Eq)

-- | Wrapper for raw GHC AST declarations with trivial Show/Eq instances.
newtype RawDecls = RawDecls { unRawDecls :: [LHsDecl GhcPs] }

instance Show RawDecls where
  show (RawDecls ds) = "<RawDecls:" ++ show (length ds) ++ ">"

instance Eq RawDecls where
  _ == _ = True  -- Ignored for equality comparisons

data ModuleInfo = ModuleInfo
  { miName           :: !ModuleName
  , miFilePath       :: !FilePath
  , miSource         :: !Text
  , miDecls          :: ![DeclInfo]
  , miImports        :: ![ImportInfo]
  , miExports        :: !(Maybe [ExportInfo])
  , miRawDecls       :: !RawDecls  -- Raw parsed declarations for dependency analysis
  , miModuleDeclRange :: !(Maybe SourceRange)
  } deriving (Show, Eq)

data Project = Project
  { projRoot    :: !FilePath
  , projModules :: !(Map ModuleName ModuleInfo)
  } deriving (Show, Eq)

data SourceEdit
  = DeleteRange !SourceRange
  | InsertAt !Int !Text
  | ReplaceRange !SourceRange !Text
  deriving (Show, Eq)

data EditPlan = EditPlan
  { epDescription :: !Text
  , epEdits       :: !(Map FilePath [SourceEdit])
  , epFileRenames :: !(Map FilePath FilePath)  -- old path → new path
  , epNewModules  :: ![ModuleName]             -- modules created by this plan
  } deriving (Show, Eq)

data RefactorOp
  = MoveDecl
    { rdDeclName     :: !Text
    , rdSourceModule :: !ModuleName
    , rdTargetModule :: !ModuleName
    }
  | CreateModule !ModuleName
  | MergeModules
    { rmSourceModule :: !ModuleName
    , rmTargetModule :: !ModuleName
    }
  | RenameModule
    { rrOldName :: !ModuleName
    , rrNewName :: !ModuleName
    }
  deriving (Show, Eq)

data DiffLine
  = DiffSame !Text
  | DiffAdded !Text
  | DiffRemoved !Text
  | DiffSeparator
  | DiffFileHeader !Text
  deriving (Show, Eq)

data DepResolution = MoveTogether | AddImport | SkipDep
  deriving (Show, Eq)

data DepEntry = DepEntry
  { deName    :: !Text
  , deKind    :: !DeclKind
  , deChoice  :: !DepResolution
  , deWarning :: !(Maybe Text)  -- e.g. "Would create orphan instance"
  } deriving (Show, Eq)

data PendingMove = PendingMove
  { pmDeclName  :: !Text
  , pmSrcModule :: !ModuleName
  , pmTgtModule :: !ModuleName
  } deriving (Show, Eq)
