module Unison.Syntax.DeclPrinter
  ( prettyDecl,
    prettyDeclW,
    prettyClassDeclW,
    prettyClassDeclWithFieldsW,
    prettyDeclHeader,
    prettyDeclOrBuiltinHeader,
    prettyTypeAlias,
    prettyTypeAliasHeader,
    getFieldAndAccessorNames,
    AccessorName,
    RenderUniqueTypeGuids (..),
  )
where

import Control.Monad.Writer (Writer, runWriter, tell)
import Data.List qualified as List
import Data.List.NonEmpty (pattern (:|))
import Data.List.NonEmpty.Extra qualified as NEL
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Unison.ConstructorReference (ConstructorReference, GConstructorReference (..))
import Unison.ConstructorType qualified as CT
import Unison.DataDeclaration (DataDeclaration, EffectDeclaration, toDataDecl)
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.Dependencies qualified as DD
import Unison.HashQualified qualified as HQ
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment qualified as NameSegment
import Unison.OrBuiltin (OrBuiltin (..))
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnvDecl (PrettyPrintEnvDecl (..))
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference (Reference, TypeReference)
import Unison.Referent qualified as Referent
import Unison.Syntax.ClassFields qualified as ClassFields
import Unison.Syntax.HashQualified qualified as HQ (toText)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.NamePrinter (prettyName, styleHashQualified'')
import Unison.Syntax.TypePrinter (runPretty)
import Unison.Syntax.TypePrinter qualified as TypePrinter
import Unison.Syntax.Var qualified as Var (namespaced)
import Unison.Type qualified as Type
import Unison.TypeAlias (TypeAlias)
import Unison.TypeAlias qualified as TypeAlias
import Unison.Util.List qualified as List
import Unison.Util.Pretty (Pretty)
import Unison.Util.Pretty qualified as P
import Unison.Util.SyntaxText qualified as S
import Unison.Var (Var)
import Unison.Var qualified as Var (freshenId, name, named)

type SyntaxText = S.SyntaxText' Reference

type AccessorName = Name

-- | Should we render unique type guids? Usually no, but in `merge` it's helpful.
data RenderUniqueTypeGuids
  = RenderUniqueTypeGuids'No
  | RenderUniqueTypeGuids'Yes

prettyDeclW ::
  (Var v) =>
  PrettyPrintEnvDecl ->
  RenderUniqueTypeGuids ->
  TypeReference ->
  HQ.HashQualified Name ->
  DD.Decl v a ->
  Writer (Set AccessorName) (Pretty SyntaxText)
prettyDeclW ppe guid r hq = \case
  Left e -> pure $ prettyEffectDecl ppe guid r hq e
  Right dd -> prettyDataDecl ppe guid r hq dd

prettyDecl ::
  (Var v) =>
  PrettyPrintEnvDecl ->
  RenderUniqueTypeGuids ->
  TypeReference ->
  HQ.HashQualified Name ->
  DD.Decl v a ->
  Pretty SyntaxText
prettyDecl ppe guid r hq d = fst . runWriter $ prettyDeclW ppe guid r hq d

-- | Render a class only when all qualified getter names can be recovered.
-- Missing names must be reported by callers that need to retain class provenance.
prettyClassDeclW ::
  (Var v) => PrettyPrintEnvDecl -> RenderUniqueTypeGuids -> TypeReference -> HQ.HashQualified Name -> DataDeclaration v a -> Maybe (Writer (Set AccessorName) (Pretty SyntaxText))
prettyClassDeclW ppe guid ref name decl = do
  typename <- HQ.toName name
  fields <- ClassFields.fields (PPED.unsuffixifiedPPE ppe) ref typename decl
  prettyClassDeclWithFieldsW ppe guid ref name decl fields

-- | Share rendering with parsed files, whose getters have source identities
-- but do not yet have checked term hashes.
prettyClassDeclWithFieldsW ::
  (Var v) => PrettyPrintEnvDecl -> RenderUniqueTypeGuids -> TypeReference -> HQ.HashQualified Name -> DataDeclaration v a -> [(Name, Type.Type v a)] -> Maybe (Writer (Set AccessorName) (Pretty SyntaxText))
prettyClassDeclWithFieldsW ppe guid ref name decl fields = do
  typename <- HQ.toName name
  let suffixified = PPED.suffixifiedPPE ppe
      field (fieldName, typ) =
        P.group $
          fmt (S.TypeReference (PPE.typeFQN suffixified ref) ref) (prettyName fieldName)
            <> fmt S.TypeAscriptionColon " :"
              `P.hang` runPretty suffixified (TypePrinter.prettyRaw Map.empty 0 typ)
      body = P.group $ fmt S.DelimiterChar "{ " <> P.sep (fmt S.DelimiterChar "," <> " " `P.orElse` "\n      ") (field <$> fields) <> fmt S.DelimiterChar " }"
  pure $ do
    tell (Set.fromList [typename `Name.joinDot` fieldName | (fieldName, _) <- fields])
    pure (prettyDataHeaderWithKeyword "class" guid name decl <> fmt S.DelimiterChar (" = " `P.orElse` "\n  = ") <> body)

prettyEffectDecl ::
  (Var v) =>
  PrettyPrintEnvDecl ->
  RenderUniqueTypeGuids ->
  TypeReference ->
  HQ.HashQualified Name ->
  EffectDeclaration v a ->
  Pretty SyntaxText
prettyEffectDecl ppe guid r name = prettyGADT ppe guid CT.Effect r name . toDataDecl

prettyGADT ::
  forall v a.
  (Var v) =>
  PrettyPrintEnvDecl ->
  RenderUniqueTypeGuids ->
  CT.ConstructorType ->
  TypeReference ->
  HQ.HashQualified Name ->
  DataDeclaration v a ->
  Pretty SyntaxText
prettyGADT env guid ctorType r name dd =
  header <> P.newline <> P.indentN 2 prettyConstructors
  where
    prettyConstructors = P.lines (printConstructor <$> orderConstructors unsuffixifiedPPE r dd ctorType)
    unsuffixifiedPPE = PPED.unsuffixifiedPPE env
    printConstructor (n, (_, _, t)) =
      prettyPattern unsuffixifiedPPE ctorType name (ConstructorReference r n)
        <> fmt S.TypeAscriptionColon " :"
          `P.hang` TypePrinter.prettySyntax (PPED.suffixifiedPPE env) t
    header = declHeader <> fmt S.ControlKeyword " where"
    declHeader = case ctorType of
      CT.Effect -> prettyEffectHeader guid name (DD.EffectDeclaration dd)
      CT.Data -> prettyDataHeader guid name dd

prettyPattern ::
  PrettyPrintEnv ->
  CT.ConstructorType ->
  HQ.HashQualified Name ->
  ConstructorReference ->
  Pretty SyntaxText
prettyPattern env ctorType namespace ref =
  styleHashQualified''
    (fmt (S.TermReference (PPE.termFQN env conRef) conRef))
    ( let strip =
            case HQ.toName namespace of
              Nothing -> id
              Just name -> HQ.stripNamespace name
       in strip (PPE.termName env conRef)
    )
  where
    conRef = Referent.Con ref ctorType

-- Order Constructors alphabetically by name,
-- regardless of their original order in the declaration.
-- This is both nice for readability and ensures stable output in diffs, since otherwise
-- constructors will jump around in order based on their hash.
-- They'll be re-ordered by hash when parsed.
orderConstructors :: (Var v) => PrettyPrintEnv -> TypeReference -> DataDeclaration v a -> CT.ConstructorType -> [(Word64, (a, v, Type.Type v a))]
orderConstructors ppe r dd ctype =
  zip [0 ..] (DD.constructors' dd)
    -- First we sort by type to ensure that identical types are adjacent.
    & List.sortOn (\(_n, (_a, _v, typ)) -> typ)
    -- Now we group by type, we need to leave identical types in their constructor order to avoid things like
    -- swapping identical constructors, e.g. False turning into True and vice versa.
    & List.groupMap (\con@(_, (_, _, typ)) -> (typ, con))
    -- Then we can sort those _groups_ by the name of the first constructor in the group.
    & List.sortOn
      ( \(_typ, group) ->
          group
            & NEL.sortOn fst
            & \case
              (n, (_, _, _)) :| _rest ->
                PPE.termName ppe (Referent.Con (ConstructorReference r n) ctype)
      )
    -- Then we flatten back out to a list of constructors.
    & foldMap (toList . snd)

-- | Does this data declaration require GADT (`where`) syntax to be displayed
-- faithfully? That's the case when some constructor is type-indexed — its result
-- type is not simply the declared type applied to its parameters in order — or
-- when a constructor introduces its own (existential) type variables. Ordinary
-- algebraic data types are all "vanilla" and keep their `=` rendering.
isGadtDecl :: forall v a. (Var v) => TypeReference -> DataDeclaration v a -> Bool
isGadtDecl r dd = not (all vanilla (DD.constructorTypes dd))
  where
    arity = length (DD.bound dd)
    vanilla :: Type.Type v a -> Bool
    vanilla ty =
      let (qvars, body) = case ty of
            Type.ForallsNamed' vs b -> (vs, b)
            _ -> ([], ty)
          result = fromMaybe body (lastMay =<< Type.unArrows body)
       in length qvars == arity && resultIsVanilla qvars result
    resultIsVanilla qvars = \case
      Type.Apps' (Type.Ref' r') args | r' == r -> map asVar args == map Just qvars
      Type.Ref' r' | r' == r -> null qvars
      _ -> False
    asVar :: Type.Type v a -> Maybe v
    asVar = \case
      Type.Var' v -> Just v
      _ -> Nothing

prettyDataDecl ::
  forall v a.
  (Var v) =>
  PrettyPrintEnvDecl ->
  RenderUniqueTypeGuids ->
  TypeReference ->
  HQ.HashQualified Name ->
  DataDeclaration v a ->
  Writer (Set AccessorName) (Pretty SyntaxText)
prettyDataDecl ppe@(PrettyPrintEnvDecl unsuffixifiedPPE suffixifiedPPE) guid r name dd
  -- A type-indexed (GADT) data declaration can't be displayed with `=` syntax;
  -- render it with `where`, reusing the same machinery as abilities.
  | isGadtDecl r dd = pure (prettyGADT ppe guid CT.Data r name dd)
  | otherwise =
      (header <>) . P.sep (fmt S.DelimiterChar (" | " `P.orElse` "\n  | "))
        <$> constructor `traverse` (orderConstructors unsuffixifiedPPE r dd CT.Data)
  where
    constructor (n, (_, _, Type.ForallsNamed' _ t)) = constructor' n t
    constructor (n, (_, _, t)) = constructor' n t
    constructor' n t = case Type.unArrows t of
      Nothing -> pure $ prettyPattern unsuffixifiedPPE CT.Data name (ConstructorReference r n)
      Just ts -> case getFieldAndAccessorNames unsuffixifiedPPE r name dd of
        Nothing ->
          pure
            . P.group
            . P.hang' (prettyPattern unsuffixifiedPPE CT.Data name (ConstructorReference r n)) "      "
            $ P.spaced (runPretty suffixifiedPPE (traverse (TypePrinter.prettyRaw Map.empty 10) (init ts)))
        Just (fieldNames, _) -> do
          tell $
            Set.fromList $
              [ case accessor of
                  Nothing -> declName `Name.joinDot` fieldName
                  Just accessor -> declName `Name.joinDot` fieldName `Name.joinDot` accessor
              | HQ.NameOnly declName <- [name],
                fieldName <- fieldNames,
                accessor <-
                  [ Nothing,
                    Just (Name.fromSegment NameSegment.setSegment),
                    Just (Name.fromSegment NameSegment.modifySegment)
                  ]
              ]
          pure . P.group $
            fmt S.DelimiterChar "{ "
              <> P.sep
                (fmt S.DelimiterChar "," <> " " `P.orElse` "\n      ")
                (field <$> zip fieldNames (init ts))
              <> fmt S.DelimiterChar " }"
    field (fname, typ) = do
      P.group $
        fmt (S.TypeReference (PPE.typeFQN suffixifiedPPE r) r) (prettyName fname)
          <> fmt S.TypeAscriptionColon " :"
            `P.hang` runPretty suffixifiedPPE (TypePrinter.prettyRaw Map.empty (-1) typ)
    header = prettyDataHeader guid name dd <> fmt S.DelimiterChar (" = " `P.orElse` "\n  = ")

-- This function determines if a data declaration "looks like a record", and if so, returns both its auto-generated
-- accessor names (such as "Pt.x.set") and field names (such as "x"). Because we generate three accessors per field,
-- there will always be three times as many accessors as there are fields.
--
-- It works by works by generating the record accessor terms for the data type, hashing these terms, and then checking
-- the `PrettyPrintEnv` for the names of those hashes.
--
-- For example, for a type named "Pt", if the names of its accessors are
--
--   `Pt.x`, `Pt.x.set`, `Pt.x.modify`, `Pt.y`, `Pt.y.set`, `Pt.y.modify`
--
-- then we will return those accessors along with the field names
--
--   `x`, `y`
--
-- This function returns `Nothing` if the given data declaration does not "look like a record".
getFieldAndAccessorNames ::
  forall v a.
  (Var v) =>
  PrettyPrintEnv ->
  TypeReference ->
  HQ.HashQualified Name ->
  DataDeclaration v a ->
  Maybe ([Name], [Name]) -- field names, accessor names
getFieldAndAccessorNames env r hqTypename dd = do
  -- If we only have a hash for the decl, then we can't know where in the namespace to look for the generated accessors,
  -- so we just give up trying to infer whether this was a record (even if it was one).
  typename <- HQ.toName hqTypename

  -- Records have exactly one constructor
  [(_, typ)] <- Just (DD.constructors dd)

  -- [ "_0", "_1"-1 ]
  let vars :: [v]
      -- We add `n` to the end of the variable name as a quick fix to #4752, but we suspect there's a more
      -- fundamental fix to be made somewhere in the term printer to automatically suffix a var name with its
      -- freshened id if it would be ambiguous otherwise.
      vars = [Var.freshenId (fromIntegral n) (Var.named ("_" <> Text.pack (show n))) | n <- [0 .. Type.arity typ - 1]]

  -- {
  --   "Pt._0"         => ( #getx    ,   pt -> match pt with Pt x _ -> x          , Pt -> Int                )
  --   "Pt._0.set"     => ( #setx    , x pt -> match pt with Pt _ y -> Pt x y     , Int -> Pt -> Pt          )
  --   "Pt._0.modify"  => ( #modifyx , f pt -> match pt with Pt x y -> Pt (f x) y , (Int -> Int) -> Pt -> Pt )
  --   "Pt._11"        => ( #gety    ,   pt -> match pt with Pt _ y -> y          , Pt -> Int                )
  --   "Pt._11.set"    => ( #sety    , y pt -> match pt with Pt x _ -> Pt x y     , Int -> Pt -> Pt          )
  --   "Pt._11.modify" => ( #modifyy , f pt -> match pt with Pt x y -> Pt x (f y) , (Int -> Int) -> Pt -> Pt )
  -- }
  hashes <- DD.hashFieldAccessors env (Name.toVar typename) vars r dd

  -- [
  --   ( #getx    , "Pt.x"        )
  --   ( #setx    , "Pt.x.set"    )
  --   ( #modifyx , "Pt.x.modify" )
  --   ( #gety    , "Pt.y"        )
  --   ( #sety    , "Pt.y.set"    )
  --   ( #modifyy , "Pt.y.modify" )
  -- ]
  let accessorNamesByHash =
        hashes
          & Map.elems
          & map \(refId, _term, _typ) ->
            (refId, HQ.toText (PPE.termName env (Referent.fromTermReferenceId refId)))

  -- {
  --   #getx    => "x"
  --   #setx    => "x"
  --   #modifyx => "x"
  --   #gety    => "y"
  --   #sety    => "y"
  --   #modifyy => "y"
  -- }
  let fieldNamesByHash =
        Map.fromList
          [ (r, f)
          | (r, n) <- accessorNamesByHash,
            let typenameText = Name.toText typename,
            typenameText `Text.isPrefixOf` n,
            let rest = Text.drop (Text.length typenameText + 1) n,
            (f, rest) <- pure $ Text.span (/= '.') rest,
            rest `elem` ["", ".set", ".modify"]
          ]

  if Map.size fieldNamesByHash == length accessorNamesByHash
    then
      Just
        ( [ Name.unsafeParseText name
          | -- "_0"
            v <- vars,
            -- #getx
            Just (ref, _, _) <- [Map.lookup (Var.namespaced (Name.toVar typename :| [v])) hashes],
            -- "x"
            Just name <- [Map.lookup ref fieldNamesByHash]
          ],
          map (Name.unsafeParseText . snd) accessorNamesByHash
        )
    else Nothing

prettyModifier :: RenderUniqueTypeGuids -> DD.Modifier -> Pretty SyntaxText
prettyModifier _ DD.Structural = fmt S.DataTypeModifier "structural"
prettyModifier RenderUniqueTypeGuids'No (DD.Unique _guid) = mempty
prettyModifier RenderUniqueTypeGuids'Yes (DD.Unique guid) = fmt S.DataTypeModifier "unique" <> ("[" <> P.text guid <> "]")

prettyDataHeader ::
  (Var v) => RenderUniqueTypeGuids -> HQ.HashQualified Name -> DD.DataDeclaration v a -> Pretty SyntaxText
prettyDataHeader = prettyDataHeaderWithKeyword "type"

prettyDataHeaderWithKeyword ::
  (Var v) => P.Pretty SyntaxText -> RenderUniqueTypeGuids -> HQ.HashQualified Name -> DD.DataDeclaration v a -> Pretty SyntaxText
prettyDataHeaderWithKeyword keyword guid name dd =
  P.sepNonEmpty
    " "
    [ prettyModifier guid (DD.modifier dd),
      fmt S.DataTypeKeyword keyword,
      styleHashQualified'' (fmt $ S.HashQualifier name) name,
      P.sep " " (fmt S.DataTypeParams . P.text . Var.name <$> DD.bound dd)
    ]

prettyEffectHeader ::
  (Var v) =>
  RenderUniqueTypeGuids ->
  HQ.HashQualified Name ->
  DD.EffectDeclaration v a ->
  Pretty SyntaxText
prettyEffectHeader guid name ed =
  P.sepNonEmpty
    " "
    [ prettyModifier guid (DD.modifier (DD.toDataDecl ed)),
      fmt S.DataTypeKeyword "ability",
      styleHashQualified'' (fmt $ S.HashQualifier name) name,
      P.sep
        " "
        (fmt S.DataTypeParams . P.text . Var.name <$> DD.bound (DD.toDataDecl ed))
    ]

prettyDeclHeader ::
  (Var v) =>
  RenderUniqueTypeGuids ->
  HQ.HashQualified Name ->
  Either (DD.EffectDeclaration v a) (DD.DataDeclaration v a) ->
  Pretty SyntaxText
prettyDeclHeader guid name = \case
  Left e -> prettyEffectHeader guid name e
  Right d -> prettyDataHeader guid name d

prettyDeclOrBuiltinHeader ::
  (Var v) =>
  RenderUniqueTypeGuids ->
  HQ.HashQualified Name ->
  DD.DeclOrBuiltin v a ->
  Pretty SyntaxText
prettyDeclOrBuiltinHeader guid name = \case
  Builtin CT.Data -> fmt S.DataTypeKeyword "builtin type " <> styleHashQualified'' (fmt $ S.HashQualifier name) name
  Builtin CT.Effect -> fmt S.DataTypeKeyword "builtin ability " <> styleHashQualified'' (fmt $ S.HashQualifier name) name
  NotBuiltin e -> prettyDeclHeader guid name e

-- | Render the header @type alias \<Name\> \<params\>@.
prettyTypeAliasHeader ::
  (Var v) =>
  HQ.HashQualified Name ->
  TypeAlias v a ->
  Pretty SyntaxText
prettyTypeAliasHeader name ta =
  P.sepNonEmpty
    " "
    [ fmt S.DataTypeKeyword "type alias",
      styleHashQualified'' (fmt $ S.HashQualifier name) name,
      P.sep " " (fmt S.DataTypeParams . P.text . Var.name <$> TypeAlias.paramNames ta)
    ]

-- | Render a complete @type alias \<Name\> \<params\> = \<body\>@ declaration.
prettyTypeAlias ::
  (Var v) =>
  PrettyPrintEnvDecl ->
  HQ.HashQualified Name ->
  TypeAlias v a ->
  Pretty SyntaxText
prettyTypeAlias (PrettyPrintEnvDecl _unsuffixifiedPPE suffixifiedPPE) name ta =
  P.group $
    prettyTypeAliasHeader name ta
      <> fmt S.DelimiterChar (" = " `P.orElse` "\n  = ")
      <> runPretty suffixifiedPPE (TypePrinter.prettyRaw Map.empty (-1) (TypeAlias.body ta))

fmt :: S.Element r -> Pretty (S.SyntaxText' r) -> Pretty (S.SyntaxText' r)
fmt = P.withSyntax
