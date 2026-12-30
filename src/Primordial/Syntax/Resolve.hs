{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Name resolution: which definition each name of a module stands for.
--
-- A module's own top-level definitions and those of other modules become 'Global'
-- names, which say what module they come from, so definitions with the same
-- name in different modules can't be confused by anything after this pass.
-- These stay a plain 'Name':
--
-- * local variables and type variables, which shadow everything else;
-- * built-in types and constructors ("Primordial.Syntax.Builtins"), while the
--   built-in values count as the prelude's.
--
-- A name that isn't in scope becomes one of a definition that this module doesn't
-- have, which the scope check reports, given the scope of what was imported ('scopeOf').
--
-- What is in scope is kept by the way it is written: an import of @Shapes@ gives
-- the names @Shapes.area@ and, if its list says so, @area@. If the latter can stand
-- for several definitions it is ambiguous, which is an error where it is used.
module Primordial.Syntax.Resolve
  ( Exports(..)
  , InScope(..)
  , builtinExports
  , called
  , definitionsOf
  , exportsOf
  , importCycles
  , imported
  , onlyPrelude
  , openly
  , overriding
  , resolveNames
  , scopeOf
  , withoutPrims
  ) where

import Primordial.Prelude

import Data.List ( partition )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Syntax.AST
import Primordial.Syntax.Builtins ( builtinValue
                                  , onlyForPrelude
                                  )
import Primordial.Syntax.Deps   ( components
                                , declBinders
                                , patBinders
                                )
import Primordial.Syntax.Fixity ( FixityEnv
                                , defaultFixities
                                )
import Primordial.Syntax.Scope  ( Scope(..)
                                , ScopeError( ScopeError )
                                , builtinScope
                                , errorSpan
                                )

-- * Exports

-- | What a module offers to others, by the names it is written with.
data Exports = Exports
  { exValues   :: Map Name Name
  , exCons     :: Map Name (Name, ConShape)
  , exTypes    :: Map Name (Name, [Name])
    -- ^ types and classes, with their constructors or methods, if they are offered too
  , exFixities :: FixityEnv
  } deriving (Eq, Show)

-- | What is known of a constructor's arguments: how many there are, and in a record,
-- their names. Whoever can use the constructor can use the fields.
data ConShape = ConShape Int [Name]
  deriving (Eq, Show)

builtinExports :: Exports
builtinExports = Exports
  { exValues   = Map.fromSet builtinValue (valueNames builtinScope)
  , exCons     = Map.mapWithKey (\n k -> (n, ConShape k [])) (conArities builtinScope)
  , exTypes    = Map.fromSet (\n -> (n, [ c | n == Name "Bool", c <- [Name "False", Name "True"] ]))
                   (typeNames builtinScope)
  , exFixities = defaultFixities
  }

-- | What programs get of the built-in names: not what is only for the prelude.
withoutPrims :: Exports -> Exports
withoutPrims ex = ex { exValues = Map.filterWithKey (\n _ -> not (onlyForPrelude n)) (exValues ex) }

-- | Everything a module defines at top level.
definitionsOf :: Module -> Exports
definitionsOf m = Exports
  { exValues   = Map.fromList [ (n, global n) | n <- [ f | DFun _ f _ <- ds ] <> [ f | DClass _ _ _ _ body <- ds, f <- methodsOf body ] ]
  , exCons     = Map.fromList
      [ (c, (global c, ConShape (length ts) fs)) | DData _ _ _ cons _ <- ds, ConDecl _ c fs ts <- cons ]
  , exTypes    = Map.fromList $
      [ (n, (global n, [ c | ConDecl _ c _ _ <- cons ])) | DData _ n _ cons _ <- ds ]
      <> [ (n, (global n, methodsOf body)) | DClass _ _ n _ body <- ds ]
      <> [ (n, (global n, [])) | DType _ n _ _ <- ds ]
  , exFixities = Map.fromList [ (n, f) | DFixity _ f ns <- ds, n <- ns ]
  }
  where
    ds     = moduleDecls m
    global = Global (nameOfModule m) . unName

-- | What a module exports: what its header lists, or everything if it has none.
exportsOf :: Module -> ([ScopeError], Exports)
exportsOf m = case moduleHeader m of
  Nothing              -> ([], own)
  Just (Header _ _ es) -> (concatMap unknown es, foldr (overriding . select own) nothing es)
  where
    own = definitionsOf m
    unknown (Entity s n withCons)
      | known own n withCons   = []
      | Map.member n (exCons own) =
          [ScopeError s ("'" <> unName n <> "' is a constructor; list its type, with all constructors: T(..)")]
      | otherwise = [ScopeError s ("this module doesn't define '" <> unName n <> "', so it can't export it")]

nothing :: Exports
nothing = Exports Map.empty Map.empty Map.empty Map.empty

-- | Whether an entry of a list stands for something. Constructors only come with
-- their types.
known :: Exports -> Name -> Bool -> Bool
known ex n withCons = Map.member n (exTypes ex) || (not withCons && Map.member n (exValues ex))

-- | The part of some exports that an entry of a list stands for: @T@ is just the type.
select :: Exports -> Entity -> Exports
select ex (Entity _ n withCons) = Exports
  { exValues   = exValues ex `Map.restrictKeys` Set.insert n cons
  , exCons     = exCons ex `Map.restrictKeys` cons
  , exTypes    = (if withCons then identity else (<&> \(t, _) -> (t, []))) (only (exTypes ex))
  , exFixities = exFixities ex `Map.restrictKeys` (if Map.member n (exValues ex) then Set.insert n cons else cons)
  }
  where
    cons = if withCons then Set.fromList (foldMap snd (Map.lookup n (exTypes ex))) else Set.empty
    only :: Map Name a -> Map Name a
    only names = names `Map.restrictKeys` Set.singleton n

-- | The first exports, and those of the second with other names.
overriding :: Exports -> Exports -> Exports
overriding a b = Exports
  { exValues   = Map.union (exValues a) (exValues b)
  , exCons     = Map.union (exCons a) (exCons b)
  , exTypes    = Map.unionWith (\(t, cs1) (_, cs2) -> (t, if null cs1 then cs2 else cs1)) (exTypes a) (exTypes b)
  , exFixities = Map.union (exFixities a) (exFixities b `Map.withoutKeys` defined)
  }
  where
    defined = Set.union (Map.keysSet (exValues a)) (Map.keysSet (exCons a))

-- * Imports

-- | What can be written in a module without defining it there. The keys are the
-- names as they are written, and each has everything it could stand for.
data InScope = InScope
  { inValues   :: Map Name (Set Name)
  , inCons     :: Map Name (Map Name ConShape)
  , inTypes    :: Map Name (Set Name)
  , inFixities :: FixityEnv
  , inModules  :: Map Text Text            -- ^ what modules are called here, and which they are
  } deriving (Eq, Show)

instance Semigroup InScope where
  a <> b = InScope
    { inValues   = Map.unionWith Set.union (inValues a) (inValues b)
    , inCons     = Map.unionWith Map.union (inCons a) (inCons b)
    , inTypes    = Map.unionWith Set.union (inTypes a) (inTypes b)
    , inFixities = Map.union (inFixities a) (inFixities b)
    , inModules  = Map.union (inModules a) (inModules b)
    }

instance Monoid InScope where
  mempty = InScope Map.empty Map.empty Map.empty Map.empty Map.empty

-- | Exports under their own names.
openly :: Exports -> InScope
openly = writtenAs identity

writtenAs :: (Name -> Name) -> Exports -> InScope
writtenAs f ex = InScope
  { inValues   = Set.singleton <$> Map.mapKeys f (exValues ex)
  , inCons     = uncurry Map.singleton <$> Map.mapKeys f (exCons ex)
  , inTypes    = Set.singleton . fst <$> Map.mapKeys f (exTypes ex)
  , inFixities = Map.mapKeys f (exFixities ex)
  , inModules  = Map.empty
  }

-- | A module as something that names can be qualified with.
called :: Text -> Text -> Exports -> InScope
called alias m ex = (writtenAs (Qualified alias . unName) ex) { inModules = Map.singleton alias m }

-- | What every module has without an import: all of the prelude, given its exports.
onlyPrelude :: Exports -> InScope
onlyPrelude prelude = openly prelude <> called preludeModule preludeModule prelude

-- | What a module's imports give it, given the exports of the prelude and of the
-- other modules. The prelude is always imported openly, and an import can only hide
-- some of that; its names with @Prelude@ in front are never hidden.
imported :: Exports -> Map Text Exports -> [Import] -> ([ScopeError], InScope)
imported prelude modules is = (errors, openly visible <> called preludeModule preludeModule prelude <> others)
  where
    (preludes, rest) = partition (\(Import _ n _ _) -> n == preludeModule) is

    visible = foldl' hide prelude [ e | Import _ _ _ (Hiding es) <- preludes, e <- es ]
    others  = fold $
      [ called alias preludeModule prelude | Import _ _ (Just alias) _ <- preludes ] <>
      [ called (fromMaybe n alias) n ex <> foldMap (openly . select ex) (listed items)
      | Import _ n alias items <- rest
      , Just ex <- [Map.lookup n modules]
      ]
    listed = \case
      Openly es -> es
      Hiding _  -> []

    errors = concatMap problems is <> aliasErrors (Map.singleton preludeModule preludeModule) is

    problems (Import s n _ items)
      | n == preludeModule = case items of
          Openly []      -> []
          Openly _       -> [ScopeError s "all of the prelude is always imported; to leave something out, write: import Prelude hiding (...)"]
          Hiding es      ->
            [ ScopeError s' ("the prelude has no '" <> unName e <> "' to hide")
            | Entity s' e _ <- es
            , Map.notMember e (exValues prelude) && Map.notMember e (exCons prelude) && Map.notMember e (exTypes prelude)
            ]
      | otherwise = case (Map.lookup n modules, items) of
          (Nothing, _)            ->
            [ScopeError s ("there is no module '" <> n <> "' (it would be in the file " <> n <> ".prim, next to the program)")]
          (Just _, Hiding _)      ->
            [ScopeError s ("only the prelude's names can be hidden; an import of '" <> n <> "' lists the names to use without '" <> n <> ".'")]
          (Just ex, Openly es)    -> concatMap (notExported n ex) es

    notExported m ex (Entity s n withCons)
      | not (known ex n withCons) = [ ScopeError s $ case [ t | (t, (_, cons)) <- Map.toList (exTypes ex), n `elem` cons ] of
          t : _ -> "'" <> unName n <> "' is a constructor; import it with its type: " <> unName t <> "(..)"
          []    -> "the module '" <> m <> "' exports no '" <> unName n <> "'" ]
      | withCons, Just (_, []) <- Map.lookup n (exTypes ex) =
          [ScopeError s ("the module '" <> m <> "' exports no constructors of '" <> unName n <> "'")]
      | otherwise = []

    aliasErrors _ [] = []
    aliasErrors seen (Import s n alias _ : later) = case Map.lookup short seen of
      Just n' | n' /= n -> ScopeError s ("'" <> short <> "' already stands for the module '" <> n' <> "'") : aliasErrors seen later
      _                 -> aliasErrors (Map.insert short n seen) later
      where
        short = fromMaybe n alias

    hide ex (Entity _ n withCons) =
      let cons = if withCons then foldMap snd (Map.lookup n (exTypes prelude)) else []
          gone = Set.fromList (n : cons)
      in Exports
        { exValues   = exValues ex `Map.withoutKeys` gone
        , exCons     = exCons ex `Map.withoutKeys` gone
        , exTypes    = Map.delete n (exTypes ex)
        , exFixities = exFixities ex `Map.withoutKeys` gone
        }

-- | Modules can't import each other in a circle. One error for each circle, where
-- the first import in it is.
importCycles :: [Module] -> [ScopeError]
importCycles ms = concat [ cycleError grp | (grp, True) <- components nodes ]
  where
    -- Two modules with the same name, which is another error, count as one here.
    nodes = [ (n, n, is) | (n, is) <- Map.toList (Map.fromListWith (flip (<>)) (map importsOf ms)) ]
    importsOf m = (nameOfModule m, [ n | Import _ n _ _ <- moduleImports m ])
    cycleError names =
      take 1 . sortOn (spanStart . errorSpan) $
        [ ScopeError s $ case names of
            [self] -> "the module '" <> self <> "' imports itself"
            _      -> "modules can't import each other in a circle: " <> T.intercalate ", " (sort names)
        | m <- ms
        , nameOfModule m `elem` names
        , Import s n _ _ <- moduleImports m
        , n `elem` names
        ]

-- | The scope that imports give a module.
scopeOf :: InScope -> Scope
scopeOf names = Scope
  { valueNames = fold (inValues names)
  , conArities = fold (inCons names) <&> \(ConShape k _) -> k
  , typeNames  = fold (inTypes names)
  }

-- * The pass

-- | A result, and the errors on the way to it.
type Resolved a = ([ScopeError], a)

-- | Resolve the names of a module (after fixity resolution), given what it
-- imports. An ambiguous name is reported where it is first used, and so is a
-- qualified one that stands for nothing.
resolveNames :: InScope -> Module -> Resolved Module
resolveNames others m@(Module header is ds) = first firstOfEach (Module header is <$> traverse top ds)
  where
    self  = nameOfModule m
    names = openly (definitionsOf m) <> others

    firstOfEach = Map.elems . Map.fromListWith (\_ e -> e) . map (\e -> (messageOf e, e))
      . sortOn (spanStart . errorSpan)
    messageOf = \case
      ScopeError _ msg -> msg
      e                -> show e

    choose :: (InScope -> Map Name (Set Name)) -> Span -> Name -> Resolved Name
    choose part s n = case (foldMap Set.toList (Map.lookup n (part names)), n) of
      ([a], _)              -> pure a
      (a : more, _)         -> ([ScopeError s (ambiguous n (a : more))], a)
      ([], Qualified q t)   -> ([ScopeError s (notThere q t)], n)
      ([], Name t)          -> pure (Global self t)
      ([], _)               -> pure n

    notThere q t = case Map.lookup q (inModules names) of
      Just m' | m' == preludeModule -> "the prelude has no '" <> t <> "'"
              | otherwise           -> "the module '" <> m' <> "' exports no '" <> t <> "'"
      Nothing -> "no module is imported as '" <> q <> "'"
        <> (if Map.member (Name q) (inCons names) then "\n  to compose functions, put spaces around the dot" else "")

    ambiguous n candidates =
      "'" <> writtenName n <> "' is ambiguous: both " <> T.intercalate " and " (map definer modules) <> " define it" <> advice
      where
        -- This module first, the prelude last.
        modules = sortOn (\d -> (d /= self, d == preludeModule, d)) (map definedIn candidates)
        advice
          | preludeModule `notElem` modules =
              "\n  leave it out of the import lists and write "
                <> T.intercalate " or " [ q <> "." <> unName n | (q, d) <- Map.toList (inModules names), d `elem` modules ]
          | otherwise =
              "\n  to use " <> maybe "" owner (head modules) <> ", begin " <> (if self == mainModule then "it" else "the module")
                <> " with: import Prelude hiding (" <> inList <> ")\n  to use the prelude's, write "
                <> (if isOperatorName n then "(Prelude." <> unName n <> ")" else "Prelude." <> unName n)
        inList = if isOperatorName n then "(" <> unName n <> ")" else unName n
        definer d
          | d == self          = here
          | d == preludeModule = "the prelude"
          | otherwise          = "'" <> d <> "'"
        owner d
          | d == self = here <> "'s"
          | otherwise = "that of '" <> d <> "'"
        here = if self == mainModule then "this program" else "this module"
    definedIn = \case
      Global d _ -> d
      _          -> preludeModule  -- a built-in type or constructor

    value    = choose inValues
    con      = choose (map Map.keysSet . inCons)
    typeName = choose inTypes

    global :: Name -> Name
    global = Global self . unName

    -- The records in scope, with their fields.
    records :: Map Name [Name]
    records = Map.mapMaybe (\(ConShape _ fs) -> if null fs then Nothing else Just fs) (fold (inCons names))

    withFields :: [Name] -> [Name]
    withFields fs = Map.keys (Map.filter (\own -> all (`elem` own) fs) records)

    -- What is given for each field of a constructor, in the order of the declaration.
    -- Nothing, if there is something wrong with it.
    arranged :: Span -> Name -> [Field a] -> Resolved (Maybe [Maybe a])
    arranged s c fs = case Map.lookup c records of
      Just own
        | null wrong -> pure (Just [ Map.lookup f given | f <- own ])
        | otherwise  -> (wrong, Nothing)
        where
          given = Map.fromList [ (f, x) | Field _ f x <- fs ]
          wrong = repeated fs <>
            [ ScopeError s' ("'" <> unName c <> "' has no field '" <> unName f <> "'; it has " <> listed own)
            | Field s' f _ <- fs, f `notElem` own ]
      Nothing
        | c `Set.member` foldMap Map.keysSet (inCons names) ->
            ([ScopeError s ("the fields of '" <> unName c <> "' have no names")], Nothing)
        | otherwise -> pure Nothing  -- the scope check reports it
    listed fs = T.intercalate ", " [ "'" <> unName f <> "'" | f <- fs ]

    repeated :: [Field a] -> [ScopeError]
    repeated = go Set.empty
      where
        go seen = \case
          []                 -> []
          Field s f _ : rest ->
            [ ScopeError s ("the field '" <> unName f <> "' is given more than once") | f `Set.member` seen ]
              <> go (Set.insert f seen) rest

    fields' :: (a -> Resolved a) -> [Field a] -> Resolved [Field a]
    fields' = traverse . traverse

    top :: Decl -> Resolved Decl
    top = \case
      DSig s ns t       -> DSig s (map global ns) <$> type' t
      DFun s n clauses  -> DFun s (global n) <$> traverse (clause Set.empty) clauses
      DData s n vs cons cls -> DData s (global n) vs <$> traverse conDecl cons
        <*> traverse (\(s', c) -> (,) s' <$> typeName s' c) cls
      DClass s ctx n v body -> DClass s <$> traverse constraint ctx <*> pure (global n) <*> pure v <*> traverse top body
      DInstance s _ ctx c t body -> do
        c' <- typeName s c
        t' <- type' t
        let homes = [ d | Global d _ <- [c', fst (spineOf t')] ]
        (,) [ ScopeError s ("an instance has to be in the module that defines the class or the type, so not in " <> thisOne)
            | self `notElem` homes ] ()
        -- The methods keep their plain names: they are those of the class, whether or not its
        -- names are in scope.
        DInstance s self <$> traverse constraint ctx <*> pure c' <*> pure t' <*> traverse (local' Set.empty) body
      DType s n vs t    -> DType s (global n) vs <$> type' t
      DFixity s f ns    -> pure (DFixity s f (map global ns))

    conDecl (ConDecl s c fs ts) = ConDecl s (global c) fs <$> traverse type' ts

    constraint (Pred s c t) = Pred s <$> typeName s c <*> type' t

    spineOf = \case
      TApp _ f _ -> spineOf f
      t          -> (typeConOf t, ())
    typeConOf = \case
      TCon _ n -> n
      _        -> Global preludeModule ""  -- lists, functions and tuples
    thisOne = if self == mainModule then "this program" else "the module '" <> self <> "'"

    -- The set holds the local variables in scope.
    local' :: Set Name -> Decl -> Resolved Decl
    local' vars = \case
      DSig s ns t      -> DSig s ns <$> type' t
      DFun s n clauses -> DFun s n <$> traverse (clause vars) clauses
      d                -> pure d

    clause vars (Clause s ps r) = Clause s <$> traverse pat ps <*> rhs (bindPats ps vars) r

    rhs vars (Rhs s body ws) = Rhs s <$> body' <*> traverse (local' vars') ws
      where
        vars' = bindDecls ws vars
        body' = case body of
          Unguarded e -> Unguarded <$> expr vars' e
          Guarded gs  -> Guarded <$> traverse guard' gs
        guard' (Guard gs c e) = Guard gs <$> expr vars' c <*> expr vars' e

    expr :: Set Name -> Expr -> Resolved Expr
    expr vars = \case
      EVar s n     -> EVar s <$> variable s n
      ECon s n     -> ECon s <$> con s n
      e@ELit{}     -> pure e
      EApp s f x   -> EApp s <$> go f <*> go x
      ERecord s n fs -> do
        c     <- con s n
        fs'   <- fields' go fs
        given <- arranged s c fs'
        case given of
          Nothing -> pure (ERecord s c fs')
          Just xs -> case [ f | (f, Nothing) <- zip (Map.findWithDefault [] c records) xs ] of
            []      -> pure (foldl' (EApp s) (ECon s c) (catMaybes xs))
            missing -> ([ScopeError s ("'" <> unName c <> "' also needs " <> listed missing)], ERecord s c fs')
      EField s e n _ -> (\e' -> EField s e' n (withFields [n])) <$> go e
      EUpdate s e fs _ -> (repeated fs, ()) *> do
        e'  <- go e
        fs' <- fields' go fs
        pure (EUpdate s e' fs' (withFields [ f | Field _ f _ <- fs ]))
      ELam s ps b  -> ELam s <$> traverse pat ps <*> expr (bindPats ps vars) b
      ELet s ds' b -> let vars' = bindDecls ds' vars
                      in ELet s <$> traverse (local' vars') ds' <*> expr vars' b
      EIf s c t e  -> EIf s <$> go c <*> go t <*> go e
      -- Nobody can write the name of the argument, so it hides nothing.
      ELamCase s as -> let x = Name "the argument"
                       in ELam s [PVar s x] . ECase s (EVar s x) <$> traverse alternative as
      ECase s e as -> ECase s <$> go e <*> traverse alternative as
      EDo s ss     -> EDo s <$> statements vars ss
      ETuple s es  -> ETuple s <$> traverse go es
      EList s es   -> EList s <$> traverse go es
      EAnn s e t   -> EAnn s <$> go e <*> type' t
      ENeg s e     -> ENeg s <$> go e
      EOp s n l r  -> EOp s <$> (if isConName n then con s n else variable s n) <*> go l <*> go r
      e@EOpSeq{}   -> pure e
      where
        go = expr vars
        variable s n
          | n `Set.member` vars = pure n
          | otherwise           = value s n
        statements vs = \case
          []                 -> pure []
          SExpr s e : rest   -> (:) <$> (SExpr s <$> expr vs e) <*> statements vs rest
          SBind s p e : rest -> (:) <$> (flip (SBind s) <$> expr vs e <*> pat p) <*> statements (bindPats [p] vs) rest
          SLet s ds' : rest  -> let vs' = bindDecls ds' vs
                                in (:) <$> (SLet s <$> traverse (local' vs') ds') <*> statements vs' rest
        alternative (CaseAlt s p r) = CaseAlt s <$> pat p <*> rhs (bindPats [p] vars) r

    pat :: Pat -> Resolved Pat
    pat = \case
      PAs s n p   -> PAs s n <$> pat p
      PCon s n ps -> PCon s <$> con s n <*> traverse pat ps
      PRecord s n fs -> do
        c     <- con s n
        fs'   <- fields' pat fs
        given <- arranged s c fs'
        pure (maybe (PRecord s c fs') (PCon s c . map (fromMaybe (PWild s))) given)
      PTuple s ps -> PTuple s <$> traverse pat ps
      PList s ps  -> PList s <$> traverse pat ps
      p           -> pure p

    type' :: Type -> Resolved Type
    type' = \case
      t@TVar{}    -> pure t
      TCon s n    -> TCon s <$> typeName s n
      TApp s f x  -> TApp s <$> type' f <*> type' x
      TFun s a b  -> TFun s <$> type' a <*> type' b
      TTuple s ts -> TTuple s <$> traverse type' ts
      TList s t   -> TList s <$> type' t
      TQual s ctx t -> TQual s <$> traverse constraint ctx <*> type' t
      TRow s ls r -> TRow s <$> traverse type' ls <*> traverse type' r

methodsOf :: [Decl] -> [Name]
methodsOf body = [ m | DSig _ ms _ <- body, m <- ms ]

bindPats :: [Pat] -> Set Name -> Set Name
bindPats ps = Set.union (Set.fromList (map snd (concatMap patBinders ps)))

bindDecls :: [Decl] -> Set Name -> Set Name
bindDecls ds = Set.union (Set.fromList (map snd (declBinders ds)))
