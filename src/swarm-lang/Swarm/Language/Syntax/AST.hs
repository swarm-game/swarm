{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- SPDX-License-Identifier: BSD-3-Clause
--
-- Types representing the surface syntax and terms for Swarm programming language.
module Swarm.Language.Syntax.AST (
  SwarmType,
  Exportation (..),
  Syntax (..),
  LetSyntax (..),
  IntegerBase (..),
  Term (..),
) where

import Control.Lens (Plated (..), Traversal')
import Control.Lens.Prism (_Just)
import Control.Lens.Tuple (_2)
import Data.Aeson.Types hiding (Key)
import Data.Data (Data, Typeable)
import Data.Data.Lens (uniplate)
import Data.Hashable (Hashable)
import Data.Text (Text)
import GHC.Generics (Generic)
import Swarm.Language.Phase
import Swarm.Language.Requirements.Type (Requirements)
import Swarm.Language.Syntax.Comments
import Swarm.Language.Syntax.Constants
import Swarm.Language.Syntax.Direction
import Swarm.Language.Syntax.Import (Anchor, ImportLoc)
import Swarm.Language.Syntax.Loc
import Swarm.Language.TDVar (TDVar)
import Swarm.Language.Types
import Swarm.Language.Var (LocVar)

------------------------------------------------------------
-- Syntax: annotation on top of Terms with SrcLoc, comments, + type
------------------------------------------------------------

type family SwarmType (phase :: Phase) where
  SwarmType Raw = ()
  SwarmType Resolved = ()
  SwarmType Inferred = UType
  SwarmType Typed = Polytype
  SwarmType Elaborated = Polytype
  SwarmType Instantiated = Polytype

-- | The surface syntax for the language, with location and type annotations.
data Syntax phase = Syntax
  { _sLoc :: SrcLoc
  , _sTerm :: Term phase
  , _sComments :: Comments
  , _sType :: SwarmType phase
  }
  deriving (Generic)

deriving instance (Eq (Anchor (ImportPhaseFor phase)), Eq (SwarmType phase)) => Eq (Syntax phase)
deriving instance (Show (Anchor (ImportPhaseFor phase)), Show (SwarmType phase)) => Show (Syntax phase)
deriving instance (Data (Anchor (ImportPhaseFor phase)), Data (SwarmType phase), Typeable phase, Typeable (ImportPhaseFor phase)) => Data (Syntax phase)
deriving instance (Hashable (Anchor (ImportPhaseFor phase)), Generic (Anchor (ImportPhaseFor phase)), Hashable (SwarmType phase)) => Hashable (Syntax phase)

instance Plated (Syntax phase) where
  {-# INLINE plate #-}
  plate :: Traversal' (Syntax phase) (Syntax phase)
  plate f syntax@(Syntax {..}) =
    case _sTerm of
      TUnit -> pure syntax
      TConst _ -> pure syntax
      TDir _ -> pure syntax
      TInt {} -> pure syntax
      TAntiInt _ -> pure syntax
      TText _ -> pure syntax
      TAntiText _ -> pure syntax
      TBool _ -> pure syntax
      TAntiSyn _ -> pure syntax
      TRobot _ -> pure syntax
      TRef _ -> pure syntax
      TRequire _ -> pure syntax
      TStock _ _ -> pure syntax
      SRequirements a s -> withTerm $ SRequirements a <$> f s
      TVar _ -> pure syntax
      SPair s1 s2 -> withTerm $ liftA2 SPair (f s1) (f s2)
      SLam a b s -> withTerm $ SLam a b <$> f s
      SApp s1 s2 -> withTerm $ liftA2 SApp (f s1) (f s2)
      SLet a b c d e g s1 s2 -> withTerm $ liftA2 (SLet a b c d e g) (f s1) (f s2)
      STydef a b c s -> withTerm $ STydef a b c <$> f s
      SBind a b c d s1 s2 -> withTerm $ liftA2 (SBind a b c d) (f s1) (f s2)
      SDelay s -> withTerm $ SDelay <$> f s
      SRcd lits -> withTerm $ SRcd <$> traverseRecord f lits
      SProj s a -> withTerm $ flip SProj a <$> f s
      SAnnotate s a -> withTerm $ flip SAnnotate a <$> f s
      SSuspend s -> withTerm $ SSuspend <$> f s
      SParens s -> withTerm $ SParens <$> f s
      TType _ -> pure syntax
      SImportIn a b s -> withTerm $ SImportIn a b <$> f s
      SExportIn a s -> withTerm $ SExportIn a <$> f s
   where
    withTerm = fmap (\y -> Syntax {_sTerm = y, ..})
    traverseRecord :: Traversal' [(LocVar, Maybe (Syntax phase))] (Syntax phase)
    traverseRecord = traverse . _2 . _Just

-- | A @let@ expression can be written either as @let x = e1 in e2@ or
--   as @def x = e1 end; e2@. This enumeration simply records which it
--   was so that we can pretty-print appropriately.
data LetSyntax = LSLet | LSDef
  deriving (Eq, Ord, Show, Bounded, Enum, Generic, Data, Hashable, ToJSON, FromJSON)

------------------------------------------------------------
-- Term: basic syntax tree
------------------------------------------------------------

-- | Base used to write an integer literal: decimal, binary, octal, or hexadecimal.
data IntegerBase = Decimal | Binary | Octal | Hexadecimal
  deriving (Eq, Ord, Show, Bounded, Enum, Generic, Data, Hashable)

-- | Terms of the Swarm language.
data Term phase
  = -- | The unit value.
    TUnit
  | -- | A constant.
    TConst Const
  | -- | A direction literal.
    TDir Direction
  | -- | An integer literal, along with the base that was used to
    --   write it.  The base is used when pretty-printing but
    --   otherwise ignored.
    TInt Integer IntegerBase
  | -- | An antiquoted Haskell variable name of type Integer.
    TAntiInt Text
  | -- | A text literal.
    TText Text
  | -- | An antiquoted Haskell variable name of type Text.
    TAntiText Text
  | -- | A Boolean literal.
    TBool Bool
  | -- | An antiquoted Haskell variable name of type Syntax.
    TAntiSyn Text
  | -- | A robot reference.  These never show up in surface syntax, but are
    --   here so we can factor pretty-printing for Values through
    --   pretty-printing for Terms.
    TRobot Int
  | -- | A memory reference.  These likewise never show up in surface syntax,
    --   but are here to facilitate pretty-printing.
    TRef Int
  | -- | Require a specific device to be installed.
    TRequire Text
  | -- | Require a certain number of an entity.
    TStock Int Text
  | -- | Primitive command to log requirements of a term.  The Text
    --   field is to store the unaltered original text of the term, for use
    --   in displaying the log message (since once we get to execution time the
    --   original term may have been elaborated, e.g. `force` may have been added
    --   around some variables, etc.)
    SRequirements Text (Syntax phase)
  | -- | A variable.
    TVar Var
  | -- | A pair.
    SPair (Syntax phase) (Syntax phase)
  | -- | A lambda expression, with or without a type annotation on the
    --   binder.
    SLam LocVar (Maybe Type) (Syntax phase)
  | -- | Function application.
    SApp (Syntax phase) (Syntax phase)
  | -- | A (recursive) let/def expression, with or without a type
    --   annotation on the variable. The @Bool@ indicates whether
    --   it is known to be recursive.
    --
    --   The @Maybe Polytype@ and @Maybe Requirements@ fields are only
    --   for annotating the requirements of a definition after
    --   typechecking; there is no way to annotate requirements in the
    --   surface syntax.
    SLet LetSyntax Bool LocVar (Maybe RawPolytype) (Maybe Polytype) (Maybe Requirements) (Syntax phase) (Syntax phase)
  | -- | A type synonym definition.  Note that this acts like a @let@
    --   (just like @def@), /i.e./ the @Syntax phase@ field is the local
    --   context over which the type definition is in scope.
    STydef (Located TDVar) Polytype (Maybe TydefInfo) (Syntax phase)
  | -- | A monadic bind for commands, of the form @c1 ; c2@ or @x <- c1; c2@.
    --
    --   The @Maybe (SwarmType phase)@ field is a place to stash the
    --   inferred type of the variable (if any) during type inference.
    --   Once type inference is complete, during elaboration we will
    --   copy the inferred type into the @Maybe Polytype@ field (since
    --   the @Maybe (SwarmType phase)@ field will be erased).
    --
    --   The @Maybe Polytype@ and @Maybe Requirements@ fields are only
    --   for annotating the type of a bind after typechecking; there
    --   is no surface syntax that allows directly annotating a bind
    --   with either one.
    SBind (Maybe LocVar) (Maybe (SwarmType phase)) (Maybe Polytype) (Maybe Requirements) (Syntax phase) (Syntax phase)
  | -- | Delay evaluation of a term, written @{...}@.  Swarm is an
    --   eager language, but in some cases (e.g. for @if@ statements
    --   and recursive bindings) we need to delay evaluation.  The
    --   counterpart to @{...}@ is @force@, where @force {t} = t@.
    --   Note that 'Force' is just a constant, whereas 'SDelay' has to
    --   be a special syntactic form so its argument can get special
    --   treatment during evaluation.
    SDelay (Syntax phase)
  | -- | Record literals @[x1 = e1, x2 = e2, x3, ...]@ Names @x@
    --   without an accompanying definition are sugar for writing
    --   @x=x@.
    SRcd [(LocVar, Maybe (Syntax phase))]
  | -- | Record projection @e.x@
    SProj (Syntax phase) Var
  | -- | Annotate a term with a type
    SAnnotate (Syntax phase) RawPolytype
  | -- | Run the given command, then suspend and wait for a new REPL
    --   input.
    SSuspend (Syntax phase)
  | -- | An explicit representation of parentheses in the input.  We
    --   need this to be able to print formatted code with parentheses
    --   and comments preserved, but we get rid of them during
    --   elaboration.
    SParens (Syntax phase)
  | -- | A type literal.
    TType Type
  | -- | Import a term containing definitions, which will be in scope
    --   in the following term.
    SImportIn Exportation (ImportLoc (ImportPhaseFor phase)) (Syntax phase)
  | -- | Re-export a name.
    SExportIn Var (Syntax phase)
  deriving (Generic)

-- | Should we re-export an imported module?
data Exportation = ReExport | NoReExport
  deriving (Eq, Show, Data, Generic, Hashable)

deriving instance (Eq (Anchor (ImportPhaseFor phase)), Eq (SwarmType phase)) => Eq (Term phase)
deriving instance (Show (Anchor (ImportPhaseFor phase)), Show (SwarmType phase)) => Show (Term phase)
deriving instance (Data (Anchor (ImportPhaseFor phase)), Data (SwarmType phase), Typeable phase, Typeable (ImportPhaseFor phase)) => Data (Term phase)
deriving instance (Generic (Anchor (ImportPhaseFor phase)), Hashable (Anchor (ImportPhaseFor phase)), Hashable (SwarmType phase)) => Hashable (Term phase)

instance (Data (Anchor (ImportPhaseFor phase)), Data (SwarmType phase), Typeable phase, Typeable (ImportPhaseFor phase)) => Plated (Term phase) where
  plate = uniplate
