{-# LANGUAGE RecordWildCards #-}

module Unison.PrintError
  ( Env,
    defaultWidth,
    ordinal,
    prettyParseError,
    prettyResolutionFailures,
    prettyVar,
    printNoteWithSource,
    renderCompilerBug,
    renderNoteAsANSI,
    renderParseErrorAsANSI,
    renderParseErrors,
    renderTypeWarnings,
    rangeForErrorNote,
    rangeForWarn,
  )
where

import Control.Lens.Tuple (_1, _2, _3, _4, _5)
import Data.Foldable qualified as Foldable
import Data.Function (on)
import Data.List (find, intersperse, sortBy)
import Data.List.Extra (nubOrd)
import Data.List.NonEmpty qualified as Nel
import Data.Map qualified as Map
import Data.Monoid (Dual (..))
import Data.Ord (comparing)
import Data.Proxy
import Data.Sequence (Seq (..))
import Data.Set qualified as Set
import Data.Set.NonEmpty (NESet)
import Data.Set.NonEmpty qualified as NES
import Data.Text qualified as Text
import Text.Megaparsec qualified as P
import Unison.ABT qualified as ABT
import Unison.Builtin.Decls (unitRef, pattern TupleType')
import Unison.ConstructorReference (ConstructorReference, GConstructorReference (..))
import Unison.DataDeclaration qualified as DD
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Kind (Kind)
import Unison.Kind qualified as Kind
import Unison.KindInference.Error qualified as KindInference
import Unison.KindInference.Error.Pretty (prettyKindError)
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment.Internal (NameSegment (NameSegment))
import Unison.Names qualified as Names
import Unison.Names.ResolutionResult qualified as Names
import Unison.Parser.Ann (Ann (..))
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pattern
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.Reference qualified as R
import Unison.Referent (Referent, pattern Ref)
import Unison.Referent qualified as Referent
import Unison.Result (Note (..))
import Unison.Result qualified as Result
import Unison.Settings qualified as Settings
import Unison.Symbol (Symbol)
import Unison.Syntax.HashQualified qualified as HQ (toText)
import Unison.Syntax.Lexer.Unison qualified as L
import Unison.Syntax.Name qualified as Name (toText)
import Unison.Syntax.NamePrinter (prettyHashQualified0)
import Unison.Syntax.Parser (Annotated, ann)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.Precedence qualified as Precedence
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Typechecker.Context qualified as C
import Unison.Typechecker.GivenResolver qualified as GR
import Unison.Typechecker.TypeError
import Unison.Typechecker.TypeVar qualified as TypeVar
import Unison.UnisonFile.Error qualified as UF
import Unison.Util.AnnotatedText (AnnotatedText)
import Unison.Util.AnnotatedText qualified as AT
import Unison.Util.ColorText (Color)
import Unison.Util.ColorText qualified as Color
import Unison.Util.Monoid (intercalateMap)
import Unison.Util.Monoid qualified as Monoid
import Unison.Util.Pretty (ColorText, Pretty)
import Unison.Util.Pretty qualified as Pr
import Unison.Util.Range (Range (..), startingLine)
import Unison.Var (Var)
import Unison.Var qualified as Var

type Env = PPE.PrettyPrintEnv

pattern Code :: Color
pattern Code = Color.Blue

pattern Type1 :: Color
pattern Type1 = Color.HiBlue

pattern Type2 :: Color
pattern Type2 = Color.Green

pattern ErrorSite :: Color
pattern ErrorSite = Color.HiRed

pattern Identifier :: Color
pattern Identifier = Color.Bold

defaultWidth :: Pr.Width
defaultWidth = 60

-- Various links used in error messages, collected here for a quick overview
structuralVsUniqueDocsLink :: (IsString a) => Pretty a
structuralVsUniqueDocsLink = "https://www.unison-lang.org/learn/language-reference/unique-types/"

fromOverHere' ::
  (Ord a) =>
  String ->
  [Maybe (Range, a)] ->
  [Maybe (Range, a)] ->
  Pretty (AnnotatedText a)
fromOverHere' s spots0 removing =
  fromOverHere s (catMaybes spots0) (catMaybes removing)

fromOverHere ::
  (Ord a) => String -> [(Range, a)] -> [(Range, a)] -> Pretty (AnnotatedText a)
fromOverHere src spots0 removing =
  let spots = toList $ Set.fromList spots0 Set.\\ Set.fromList removing
   in case length spots of
        0 -> mempty
        1 -> "\n  from right here:\n\n" <> showSource src spots
        _ -> "\n  from these spots, respectively:\n\n" <> showSource src spots

styleAnnotated :: (Annotated a) => sty -> a -> Maybe (Range, sty)
styleAnnotated sty a = (,sty) <$> rangeForAnnotated a

style :: s -> String -> Pretty (AnnotatedText s)
style sty str = Pr.lit . AT.annotate sty $ fromString str

-- | Applies the color highlighting for `Code`, but also quotes the code, to separate it from the containing context.
quoteCode :: String -> Pretty ColorText
quoteCode = Pr.backticked . style Code

stylePretty :: Color -> Pretty ColorText -> Pretty ColorText
stylePretty = Pr.map . AT.annotate

describeStyle :: Color -> Pretty ColorText
describeStyle ErrorSite = "in " <> style ErrorSite "red"
describeStyle Type1 = "in " <> style Type1 "blue"
describeStyle Type2 = "in " <> style Type2 "green"
describeStyle _ = ""

-- Render an informational typechecking note
renderTypeInfo ::
  forall v loc sty.
  (Var v, Annotated loc, Ord loc, Show loc) =>
  TypeInfo v loc ->
  Env ->
  Pretty (AnnotatedText sty)
renderTypeInfo i env = case i of
  TopLevelComponent {..} -> case definitions of
    [def] ->
      Pr.wrap "🌟 I found and typechecked a definition:"
        <> Pr.newline
        <> mconcat
          (renderOne def)
    [] -> mempty
    _ ->
      Pr.wrap "🎁 These mutually dependent definitions typechecked:"
        <> Pr.newline
        <> intercalateMap Pr.newline (foldMap ("\t" <>) . renderOne) definitions
  where
    renderOne :: (IsString s) => (v, Type v loc, RedundantTypeAnnotation) -> [s]
    renderOne (v, typ, _) =
      [fromString . Text.unpack $ Var.name v, " : ", renderType' env typ]

-- Renders warnings in a more compact way than just giving the same
-- message for each.
--
-- Note: there is only one warning right now. When more are added,
-- this will need to separate out the warnings first.
renderTypeWarnings ::
  (Var v, Annotated loc, Ord loc, Show loc) =>
  Env ->
  String ->
  [C.Warn v loc] ->
  Pretty ColorText
renderTypeWarnings env src ws
  | null ws = ""
  | otherwise = mconcat $ header ++ (ws >>= occurrence) ++ footer
  where
    multi = length ws > 1

    hand = if multi then "handlers" else "handler"
    article = if multi then "some" else "a"

    header =
      [ "\x1f914 I found ",
        article,
        " suspicious recursive ability ",
        hand,
        ".\n\n",
        "The recursive occurrences of the ",
        hand,
        " are called at a subset\n",
        "of the declared abilities, which might indicate that a separate\n",
        "handler is installed for each recursive call.",
        "\n\n",
        "To avoid performance problems, each handler should be installed\n",
        "only once.",
        "\n\n"
      ]

    footer =
      [ "To avoid this warning, you can give explicit types to the arguments\n",
        "of the recursive call to the handler."
      ]

    occurrence (C.AbilityConcreteSubset want have tm _ctx) =
      [ "The argument:\n\n",
        showSourceMaybes src [(,Type1) <$> rangeForAnnotated tm],
        "\nonly needs the abilities:\n\n    ",
        style Type1 $
          mconcat ["{", commas (renderType' env) want, "}"],
        "\n\n",
        "but the available abilities are:",
        "\n\n    ",
        style Type2 $
          mconcat ["{", commas (renderType' env) have, "}"],
        "\n\n"
      ]

-- Render a type error
renderTypeError ::
  forall v loc.
  (Var v, Annotated loc, Ord loc, Show loc) =>
  TypeError v loc ->
  Env ->
  String ->
  Pretty ColorText
renderTypeError e env src = case e of
  BooleanMismatch {..} ->
    mconcat
      [ Pr.wrap $
          mconcat
            [ preamble,
              " ",
              style Type1 "Boolean",
              ", but this one is ",
              style Type2 (renderType' env foundType),
              ":"
            ],
        Pr.lineSkip,
        showSourceMaybes src [siteS],
        fromOverHere' src [typeS] [siteS],
        debugNoteLoc $
          mconcat
            [ "loc debug:",
              "\n  mismatchSite: ",
              annotatedToEnglish mismatchSite,
              "\n     foundType: ",
              annotatedToEnglish foundType,
              "\n"
            ],
        debugSummary note
      ]
    where
      siteS = styleAnnotated Type2 mismatchSite
      typeS = styleAnnotated Type2 foundType
      preamble = case getBooleanMismatch of
        CondMismatch ->
          "The condition for an "
            <> style ErrorSite "if"
            <> "-expression has to be"
        AndMismatch ->
          "The arguments to " <> style ErrorSite "&&" <> " have to be"
        OrMismatch ->
          "The arguments to " <> style ErrorSite "||" <> " have to be"
        GuardMismatch ->
          "The guard expression for a "
            <> style ErrorSite "match"
            <> "/"
            <> style ErrorSite "with"
            <> " has to be"
  ExistentialMismatch {..} ->
    mconcat
      [ Pr.lines
          [ Pr.wrap preamble,
            "",
            "Here, one   is:  " <> style Type1 (renderType' env expectedType),
            "and another is:  " <> style Type2 (renderType' env foundType),
            ""
          ],
        Pr.lineSkip,
        showSourceMaybes src [mismatchSiteS, expectedLocS],
        fromOverHere'
          src
          [expectedTypeS, mismatchedTypeS]
          [mismatchSiteS, expectedLocS],
        intLiteralSyntaxTip mismatchSite expectedType,
        debugNoteLoc $
          mconcat
            [ "\nloc debug:",
              "\n  mismatchSite: ",
              annotatedToEnglish mismatchSite,
              "\n     foundType: ",
              annotatedToEnglish foundType,
              "\n  expectedType: ",
              annotatedToEnglish expectedType,
              "\n   expectedLoc: ",
              annotatedToEnglish expectedLoc,
              "\n"
            ],
        debugSummary note
      ]
    where
      mismatchedTypeS = styleAnnotated Type2 foundType
      mismatchSiteS = styleAnnotated Type2 mismatchSite
      expectedTypeS = styleAnnotated Type1 expectedType
      expectedLocS = styleAnnotated Type1 expectedLoc
      preamble = case getExistentialMismatch of
        IfBody ->
          mconcat
            [ "The ",
              style ErrorSite "else",
              " clause of an ",
              style ErrorSite "if",
              " expression needs to have the same type as the ",
              style ErrorSite "then",
              " clause."
            ]
        ListBody -> "All the elements of a list need to have the same type."
        CaseBody ->
          mconcat
            [ "Each case of a ",
              style ErrorSite "match",
              "/",
              style ErrorSite "with",
              " expression ",
              "need to have the same type."
            ]
  ActionRestrictionFailure {..} ->
    mconcat
      [ Pr.lines
          [ "I found an action in a block with a type of:",
            "",
            Pr.indentN 4 . style Type1 $ renderType' env foundType,
            "",
            showSourceMaybes
              src
              [(,Type1) <$> rangeForAnnotated mismatchSite],
            Pr.wrap . mconcat $
              [ "All actions are expected to have a type of",
                style Type2 "Unit",
                "to catch accidental delayed values. To explicitly",
                "ignore a result, use:"
              ],
            "",
            Pr.indentN 4 $ style Type1 "_ = <expr>"
          ],
        debugSummary note
      ]
  FunctionUnderApplied {..} ->
    let expectedTypeStr = style Type2 (renderType' env expectedLeaf)
        actualTypeStr = style ErrorSite (renderType' env foundLeaf)
     in mconcat
          [ "This call-site has type " <> actualTypeStr <> ":\n",
            showSourceMaybes src [styleAnnotated ErrorSite foundLeaf],
            "\n\n",
            "But I expected the type " <> expectedTypeStr <> " because of:\n",
            showSourceMaybes
              src
              [ (,Type1) . startingLine <$> (rangeForAnnotated mismatchSite),
                (,Type2) <$> rangeForAnnotated expectedLeaf
              ],
            "\n\n",
            Pr.lines
              [ "It looks like the function application is missing these arguments:\n",
                Pr.indentN 2 $ Monoid.intercalateMap ", " (style Type2 . renderType' env) needArgs
              ],
            unitHint,
            intLiteralSyntaxTip mismatchSite expectedType,
            debugNoteLoc
              . mconcat
              $ [ "\nloc debug:",
                  "\n  mismatchSite: ",
                  annotatedToEnglish mismatchSite,
                  "\n     foundType: ",
                  annotatedToEnglish foundType,
                  "\n     foundLeaf: ",
                  annotatedToEnglish foundLeaf,
                  "\n  expectedType: ",
                  annotatedToEnglish expectedType,
                  "\n  expectedLeaf: ",
                  annotatedToEnglish expectedLeaf,
                  "\n"
                ],
            debugSummary note
          ]
    where
      unitHintMsg =
        "\nHint: Actions within a block must have type "
          <> style Type2 (renderType' env expectedLeaf)
          <> ".\n"
          <> "      Use "
          <> style Type1 "_ = <expr>"
          <> " to ignore a result."
      unitHint = if giveUnitHint then unitHintMsg else ""
      giveUnitHint = case expectedType of
        Type.Ref' u | u == unitRef -> case mismatchSite of
          Term.Let1Named' v _ _ -> Var.isAction v
          _ -> False
        _ -> False
  NotFunctionApplication {..} ->
    case Type.arityIgnoringEffects ft of
      0 ->
        mconcat
          [ "It looks like" <> style ErrorSite " this " <> "expression is being called like a function:\n\n",
            annotatedAsStyle ErrorSite src f,
            "\n\nbut the thing being applied has the type:\n\n",
            style Type2 (renderType' env ft),
            "\n\nWhich doesn't expect any arguments.",
            "\n\n",
            debugSummary note
          ]
      arity ->
        mconcat
          [ "It looks like" <> style ErrorSite " this " <> "function call:\n\n",
            annotatedAsStyle ErrorSite src f,
            "\n\nis being applied to ",
            Pr.blue $ Pr.shown (length args),
            " arguments, but it has the type\n\n",
            Pr.indentN 2 $ style Type2 (renderType' env ft),
            "\n\nwhich only accepts ",
            Pr.blue $ Pr.shown arity,
            maybePlural " argument" arity <> ".\n\n",
            "Maybe you applied the function to too many arguments?\n\n",
            debugSummary note
          ]
    where
      maybePlural word n
        | n == 1 = word
        | otherwise = word <> "s"
  FunctionApplication {..} ->
    let fte = Type.removePureEffects False ft
        fteFreeVars = Set.map TypeVar.underlying $ ABT.freeVars fte
        showVar (v, _t) = Set.member v fteFreeVars
        solvedVars' = filter showVar solvedVars
     in mconcat
          [ Pr.lines
              [ Pr.wrap $
                  "The "
                    <> ordinal argNum
                    <> " argument to "
                    <> Pr.backticked (style ErrorSite (renderTerm env f)),
                "",
                "          has type:  " <> style Type2 (renderType' env foundType),
                "    but I expected:  " <> style Type1 (renderType' env expectedType),
                "",
                showSourceMaybes
                  src
                  [ (,Type1) <$> rangeForAnnotated expectedType,
                    (,Type2) <$> rangeForAnnotated foundType,
                    (,Type2) <$> rangeForAnnotated arg,
                    (,ErrorSite) <$> rangeForAnnotated f
                  ]
              ],
            intLiteralSyntaxTip arg expectedType,
            shadowedTypeTip (renderTerm env f) (renderType' env foundType) (renderType' env expectedType),
            -- todo: factor this out and use in ExistentialMismatch and any other
            --       "recursive subtypes" situations
            case leafs of
              Nothing -> mempty
              Just (foundLeaf, expectedLeaf) ->
                Pr.lines
                  [ "",
                    "The mismatch is because these types differ:\n",
                    Pr.indentN 2 $ style Type2 (renderType' env foundLeaf),
                    Pr.indentN 2 $ style Type1 (renderType' env expectedLeaf),
                    ""
                  ]
                  <> showSourceMaybes
                    src
                    [ (,Type1) <$> rangeForAnnotated expectedLeaf,
                      (,Type2) <$> rangeForAnnotated foundLeaf
                    ],
            case solvedVars' of
              _ : _ ->
                let go :: (v, C.Type v loc) -> Pretty ColorText
                    go (v, t) =
                      mconcat
                        [ " ",
                          renderVar v,
                          " = ",
                          style ErrorSite (renderType' env t),
                          ", from here:\n\n",
                          showSourceMaybes
                            src
                            [(,ErrorSite) <$> rangeForAnnotated t],
                          "\n"
                        ]
                 in mconcat
                      [ "\n",
                        "because the ",
                        style ErrorSite (renderTerm env f),
                        " function has type",
                        "\n\n",
                        "  ",
                        renderType' env fte,
                        "\n\n",
                        "where:",
                        "\n\n",
                        mconcat (go <$> solvedVars')
                      ]
              [] -> mempty,
            debugNoteLoc
              . mconcat
              $ [ "\nloc debug:",
                  style ErrorSite "\n             f: ",
                  annotatedToEnglish f,
                  style Type2 "\n     foundType: ",
                  annotatedToEnglish foundType,
                  style Type1 "\n  expectedType: ",
                  annotatedToEnglish expectedType
                  -- , "\n   expectedLoc: ", annotatedToEnglish expectedLoc
                ],
            debugSummary note
          ]
  Mismatch {..} ->
    mconcat
      [ Pr.lines
          [ "I found a value  of type:  " <> style Type1 (renderType' env foundType),
            "where I expected to find:  " <> style Type2 (renderType' env expectedType)
          ],
        "\n\n",
        showSourceMaybes
          src
          [ (,Type1) . startingLine <$> (rangeForAnnotated mismatchSite),
            (,Type2) <$> rangeForAnnotated expectedLeaf
          ],
        fromOverHere'
          src
          [styleAnnotated Type1 foundLeaf]
          [styleAnnotated Type2 expectedLeaf],
        missingDelayHint,
        unitHint,
        intLiteralSyntaxTip mismatchSite expectedType,
        debugNoteLoc
          . mconcat
          $ [ "\nloc debug:",
              "\n  mismatchSite: ",
              annotatedToEnglish mismatchSite,
              "\n     foundType: ",
              annotatedToEnglish foundType,
              "\n     foundLeaf: ",
              annotatedToEnglish foundLeaf,
              "\n  expectedType: ",
              annotatedToEnglish expectedType,
              "\n  expectedLeaf: ",
              annotatedToEnglish expectedLeaf,
              "\n"
            ],
        debugSummary note
      ]
    where
      missingDelayHint = case additionalInfo of
        Nothing -> ""
        Just MissingDelay ->
          Pr.lines
            [ "I expected the expression to be delayed, but it was not.",
              "Are you missing a `do`?"
            ]
        Just SuperfluousDelay ->
          Pr.lines
            [ "",
              "I didn't expect this expression to be delayed, but it was.",
              "Are you using a `do` where you don't need one,",
              "or are you missing a `()` to force an expression?"
            ]
      unitHintMsg =
        "\nHint: Actions within a block must have type "
          <> style Type2 (renderType' env expectedLeaf)
          <> ".\n"
          <> "      Use "
          <> style Type1 "_ = <expr>"
          <> " to ignore a result."
      unitHint = if giveUnitHint then unitHintMsg else ""
      giveUnitHint = case expectedType of
        Type.Ref' u | u == unitRef -> case mismatchSite of
          Term.Let1Named' v _ _ -> Var.isAction v
          _ -> False
        _ -> False
  AbilityCheckFailure {..}
    | [tv@(Type.Var' ev)] <- ambient,
      ev `Set.member` foldMap Type.freeVars requested ->
        mconcat
          [ "I tried to infer a cyclic ability.",
            "\n\n",
            "The expression ",
            describeStyle ErrorSite,
            " was inferred to require the ",
            case length requested of
              1 -> "ability: "
              _ -> "abilities: ",
            "\n\n    {",
            commas (renderType' env) requested,
            "}",
            "\n\n",
            "where `",
            renderType' env tv,
            "` is its overall abilities.",
            "\n\n",
            "I need a type signature to help figure this out.",
            "\n\n",
            annotatedAsErrorSite src abilityCheckFailureSite,
            debugSummary note
          ]
  AbilityCheckFailure {..}
    | C.InSubtype {} :<| _ <- C.path note ->
        mconcat
          [ "The expression ",
            describeStyle ErrorSite,
            "\n\n",
            "              needs the abilities: {",
            commas (renderType' env) requested,
            "}\n",
            "  but was assumed to only require: {",
            commas (renderType' env) ambient,
            "}",
            "\n\n",
            "This is likely a result of using an un-annotated ",
            "function as an argument with concrete abilities. ",
            "Try adding an annotation to the function definition whose ",
            "body is red.",
            "\n\n",
            annotatedAsErrorSite src abilityCheckFailureSite,
            debugSummary note
          ]
  AbilityCheckFailure {..} ->
    mconcat
      [ "The expression ",
        describeStyle ErrorSite,
        " ",
        case toList requested of
          [] -> error "unpossible"
          [e] -> "needs the {" <> renderType' env e <> "} ability,"
          requested ->
            " needs these abilities: {"
              <> commas (renderType' env) requested
              <> "},",
        " but ",
        case toList ambient of
          [] -> "this location does not have access to any abilities."
          [e] ->
            "this location only has access to the {"
              <> renderType' env e
              <> "} ability,"
          ambient ->
            "this location only has access to these abilities: "
              <> "{"
              <> commas (renderType' env) ambient
              <> "}",
        "\n\n",
        annotatedAsErrorSite src abilityCheckFailureSite,
        case (toList requested, toList ambient) of
          ([e], [e']) -> shadowedTypeTip "the code" (renderType' env e') (renderType' env e)
          ([e], []) -> shadowedAbilityTip (renderType' env e)
          _ -> mempty,
        debugSummary note
      ]
  AbilitySubtypeFailure {..} ->
    mconcat
      [ "I found an ability mismatch when checking the expression ",
        describeStyle ErrorSite,
        "\n",
        showSourceMaybes
          src
          [ (,Type1) <$> rangeForAnnotated tsup,
            (,Type2) <$> rangeForAnnotated tsub,
            (,ErrorSite) <$> rangeForAnnotated abilityCheckFailureSite
          ],
        "\n",
        Pr.lines $
          [ "The check that",
            "",
            Pr.indentN 4 . style Type1 $ renderType' env tsub,
            "",
            "is a subtype of",
            "",
            Pr.indentN 4 . style Type2 $ renderType' env tsup,
            "",
            "failed because",
            "",
            Pr.indentN 4 . style Type1 $
              "{" <> commas (renderType' env) sub <> "}",
            "",
            "is not a subtype of",
            "",
            Pr.indentN 4 . style Type2 $
              "{" <> commas (renderType' env) sup <> "}"
          ],
        "\n\n",
        debugSummary note
      ]
  AbilityEqFailure {..} ->
    mconcat
      [ "I found an ability mismatch when checking the expression ",
        describeStyle ErrorSite,
        "\n",
        showSourceMaybes
          src
          [ (,Type1) <$> rangeForAnnotated tlhs,
            (,Type2) <$> rangeForAnnotated trhs,
            (,ErrorSite) <$> rangeForAnnotated abilityCheckFailureSite
          ],
        "\n",
        Pr.lines $
          [ "When trying to match",
            "",
            Pr.indentN 4 . style Type1 $ renderType' env tlhs,
            "",
            "with",
            "",
            Pr.indentN 4 . style Type2 $ renderType' env trhs,
            "",
            case (lhs, rhs) of
              ([], _) ->
                mconcat
                  [ "the right hand side contained extra abilities: ",
                    style Type2 $ "{" <> commas (renderType' env) rhs <> "}"
                  ]
              (_, []) ->
                mconcat
                  [ "the left hand side contained extra abilities: ",
                    style Type1 $ "{" <> commas (renderType' env) lhs <> "}"
                  ]
              _ ->
                Pr.wrap . mconcat $
                  [ " I could not make ",
                    style Type1 $ "{" <> commas (renderType' env) lhs <> "}",
                    " on the left compatible with ",
                    style Type2 $ "{" <> commas (renderType' env) rhs <> "}",
                    " on the right."
                  ]
          ],
        "\n\n",
        debugSummary note
      ]
  AbilityEqFailureFromAp {..} ->
    mconcat
      [ "I found an ability mismatch when checking the application",
        "\n\n",
        showSourceMaybes
          src
          [ (,Type1) <$> rangeForAnnotated expectedSite,
            (,Type2) <$> rangeForAnnotated mismatchSite
          ],
        "\n\n",
        Pr.wrap $
          mconcat
            [ "When trying to match ",
              style Type1 $ renderType' env tlhs,
              " with ",
              style Type2 $ renderType' env trhs,
              case (lhs, rhs) of
                ([], _) ->
                  mconcat
                    [ "the right hand side contained extra abilities: ",
                      style Type2 $ "{" <> commas (renderType' env) rhs <> "}"
                    ]
                (_, []) ->
                  mconcat
                    [ "the left hand side contained extra abilities: ",
                      style Type1 $ "{" <> commas (renderType' env) lhs <> "}"
                    ]
                _ ->
                  mconcat
                    [ " I could not make ",
                      style Type1 $ "{" <> commas (renderType' env) lhs <> "}",
                      " on the left compatible with ",
                      style Type2 $ "{" <> commas (renderType' env) rhs <> "}",
                      " on the right."
                    ]
            ],
        "\n\n",
        debugSummary note
      ]
  AbilityInstantiationFailure _v want site _ ->
    mconcat $
      [ Pr.wrap . mconcat $
          [ "I wasn't able to solve for an implicit effect variable ",
            "when checking the definition:"
          ],
        "\n\n",
        showSourceMaybes src [(,Type1) <$> rangeForAnnotated site],
        "\n",
        Pr.wrap . mconcat $
          [ "This is likely due to a recursive function using ",
            "abilities where the signature does not specify the ",
            "abilities used. It may also be from a variable ",
            "introduced by an ability match escaping its scope."
          ],
        "\n\n",
        Pr.wrap . mconcat $
          [ "In the first case, I think the abilities should be",
            "similar to"
          ],
        "\n\n",
        Pr.indentN 4 . style Type1 $
          "{" <> commas (renderType' env) want <> "}",
        "\n\n",
        Pr.wrap . mconcat $
          [ "Please adjust the signature to include the ability ",
            "annotation on the arrow."
          ]
      ]
  UnguardedLetRecCycle vs locs _ ->
    mconcat
      [ "These definitions depend on each other cyclically but aren't guarded ",
        "by a lambda: " <> intercalateMap ", " renderVar vs,
        "\n",
        showSourceMaybes src [(,ErrorSite) <$> rangeForAnnotated loc | loc <- locs]
      ]
  UnknownType {..} ->
    mconcat
      [ if ann typeSite == Intrinsic
          then "I don't know about the builtin type " <> style ErrorSite (renderVar unknownTypeV) <> ". "
          else
            if ann typeSite == External
              then "I don't know about the type " <> style ErrorSite (renderVar unknownTypeV) <> ". "
              else
                "I don't know about the type "
                  <> style ErrorSite (renderVar unknownTypeV)
                  <> ":\n"
                  <> annotatedAsErrorSite src typeSite,
        "Make sure it's imported and spelled correctly."
      ]
  UncoveredPatterns loc tms ->
    mconcat
      [ Pr.hang
          "Pattern match doesn't cover all possible cases:"
          (annotatedAsErrorSite src loc),
        "\n\n"
      ]
      <> Pr.hang
        "Patterns not matched:\n"
        ( Pr.bulleted
            (map (\x -> Pr.lit (renderPattern env x)) (Nel.toList tms))
        )
  RedundantPattern loc ->
    Pr.hang
      "This case would be ignored because it's already covered by the preceding case(s):"
      (annotatedAsErrorSite src loc)
  KindInferenceFailure ke ->
    let prettyTyp t = Pr.bold (renderType' env t)
        showSource = showSourceMaybes src . map (\(loc, color) -> (,color) <$> rangeForAnnotated loc)
     in prettyKindError prettyTyp showSource Type1 Type2 env ke
  RunWatchTypeMismatch runWatchType watchSite note ->
    mconcat
      [ Pr.wrap $
          "I was expecting this"
            <> Pr.group (style ErrorSite "run>")
            <> "watch expression to be a subtype of:",
        "\n\n",
        Pr.indentN 2 (style Type2 "'{IO, Exception} a"),
        "\n\n",
        Pr.wrap "but it actually has type:",
        "\n\n",
        Pr.indentN 2 (style Type1 (renderType' env runWatchType)),
        "\n\n",
        annotatedAsErrorSite src watchSite,
        debugSummary note
      ]
  UnknownTerm {..}
    | Var.typeOf unknownTermV == Var.MissingResult ->
        Pr.lines
          [ Pr.wrap "The last element of a block must be an expression, but this is a definition:",
            "",
            annotatedAsErrorSite src termSite,
            Pr.wrap $ "Try adding an expression at the end of the block." <> msg,
            "",
            Pr.wrap $
              "Hint: Did you mean to use "
                <> style Code "=="
                <> " (equality check) instead of "
                <> style Code "="
                <> " (which introduces a definition)?"
          ]
    where
      msg = case expectedType of
        Type.Var' (TypeVar.Existential {}) -> mempty
        _ -> Pr.wrap $ "It should be of type " <> Pr.group (style Type1 (renderType' env expectedType) <> ".")
  UnknownTerm {..} ->
    let (suggestionsRightNameRightType, suggestionsRightNameWrongType, suggestionsWrongNameRightType, suggestionsSimilarNameRightType, suggestionsSimilarNameWrongType) =
          foldr
            sep
            id
            (sortBy (comparing length <> compare `on` (Name.segments . C.suggestionName)) suggestions)
            ([], [], [], [], [])
        sep s@(C.Suggestion _ _ _ match) r =
          case match of
            C.Exact -> (_1 %~ (s :)) . r
            C.RightNameWrongType -> (_2 %~ (s :)) . r
            C.WrongNameRightType -> (_3 %~ (s :)) . r
            C.SimilarNameRightType -> (_4 %~ (s :)) . r
            C.SimilarNameWrongType -> (_5 %~ (s :)) . r
        undefinedSymbolHelp =
          mconcat
            [ case expectedType of
                Type.Var' (TypeVar.Existential {}) ->
                  Pr.wrap "I also don't know what type it should be."
                _ ->
                  mconcat
                    [ Pr.wrap "I think its type should be:",
                      "\n\n",
                      Pr.indentN 4 (style Type1 (renderType' env expectedType))
                    ],
              "\n\n",
              Pr.hang
                "Some common causes of this error include:"
                ( Pr.bulleted
                    [ Pr.wrap "Your current namespace is too deep to contain the definition in its subtree",
                      Pr.wrap "The definition is part of a library which hasn't been added to this project",
                      Pr.wrap "You have a typo in the name"
                    ]
                )
            ]

        -- Handle various types of transitions
        -- The suggestions should be ordered such that handling the first set of suggestions that is non-empty is sufficient
        handleSuggestions (suggestionsRightNameRightType, _, _, _, _)
          | not $ null suggestionsRightNameRightType =
              mconcat
                [ Pr.wrap
                    ( mconcat
                        [ mconcat
                            [ "The name ",
                              style Identifier (Var.nameStr unknownTermV),
                              " is ambiguous. "
                            ],
                          case expectedType of
                            Type.Var' (TypeVar.Existential {}) -> "I couldn't narrow it down by type, as any type would work here."
                            _ ->
                              "Its type should be:\n\n"
                                <> Pr.indentN 4 (style Type1 (renderType' env expectedType))
                        ]
                    ),
                  "\n\n",
                  Pr.wrap "I found some terms in scope that have matching names and types. Was any of these what you wanted?",
                  "\n\n",
                  intercalateMap "\n" (renderSuggestion env) suggestionsRightNameRightType
                ]
        handleSuggestions (_, suggestionsRightNameWrongType, _, _, _)
          | not $ null suggestionsRightNameWrongType =
              let helpMeOut =
                    Pr.wrap
                      ( mconcat
                          [ "Help me out by",
                            Pr.bold "using a more specific name here",
                            "or",
                            Pr.bold "adding a type annotation."
                          ]
                      )
               in Pr.wrap
                    ( "The name "
                        <> style Identifier (Var.nameStr unknownTermV)
                        <> " is ambiguous. I tried to resolve it by type but"
                    )
                    <> " "
                    <> case expectedType of
                      Type.Var' (TypeVar.Existential {}) -> Pr.wrap ("its type could be anything." <> helpMeOut) <> "\n"
                      _ ->
                        mconcat
                          [ Pr.wrap $
                              mconcat
                                [ "no term with that name would pass typechecking.",
                                  "I think its type should be:"
                                ],
                            "\n\n",
                            Pr.indentN 4 (style Type1 (renderType' env expectedType)),
                            "\n\n",
                            Pr.wrap
                              ( mconcat
                                  [ "If that's not what you expected, you may have a type error somewhere else in your code.",
                                    helpMeOut
                                  ]
                              )
                          ]
                    <> "\n\n"
                    <> formatWrongs preambleRightNameWrongType suggestionsRightNameWrongType
        handleSuggestions (_, _, suggestionsSimilarNameRightType, _, _)
          | not $ null suggestionsSimilarNameRightType =
              formatWrongs preambleSimilarNameRightType suggestionsSimilarNameRightType
        handleSuggestions (_, _, _, suggestionsWrongNameRightType, suggestionsSimilarNameWrongType)
          | not $ null (suggestionsSimilarNameWrongType ++ suggestionsWrongNameRightType) =
              let wrongs = formatWrongs preambleDifferentNameWrongType (suggestionsSimilarNameWrongType ++ suggestionsWrongNameRightType)
               in mconcat
                    [ case expectedType of
                        Type.Var' (TypeVar.Existential {}) -> Pr.wrap ("its type could be anything.") <> "\n"
                        _ ->
                          mconcat
                            [ "I think its type should be:",
                              "\n\n",
                              Pr.indentN 4 (style Type1 (renderType' env expectedType))
                            ],
                      "\n\n",
                      wrongs
                    ]
        handleSuggestions (_, _, _, _, _) = undefinedSymbolHelp
     in mconcat
          [ "I couldn't figure out what ",
            style ErrorSite (Var.nameStr unknownTermV),
            " refers to here:\n\n",
            annotatedAsErrorSite src termSite,
            "\n",
            handleSuggestions (suggestionsRightNameRightType, suggestionsRightNameWrongType, suggestionsWrongNameRightType, suggestionsSimilarNameRightType, suggestionsSimilarNameWrongType)
          ]
  DuplicateDefinitions {..} ->
    mconcat
      [ Pr.wrap $
          mconcat
            [ "I found",
              Pr.shown (length defns),
              names,
              "with multiple definitions:"
            ],
        Pr.lineSkip,
        Pr.spaced ((\(v, _locs) -> renderVar v) <$> defns),
        debugSummary note
      ]
    where
      names =
        case defns of
          _ Nel.:| [] -> "name"
          _ -> "names"
  MissingRecordField {missingFieldName, fieldType, recordWithField, recordWithoutField} ->
    Pr.lines
      [ Pr.wrap "I expected this record: ",
        "",
        annotatedAsErrorSite src recordWithoutField,
        "",
        "to have the field",
        Pr.indentN 2 $
          ( style Type2 $
              (Text.unpack missingFieldName)
                <> ": "
                <> (renderType' env fieldType)
          ),
        "",
        "so that it would match the type:",
        Pr.indentN 2 $
          ( Pr.lines
              [ "",
                style Type2 (renderType' env recordWithField),
                ""
              ]
          ),
        "",
        Pr.wrap "from here: ",
        "",
        annotatedAsStyle Type1 src fieldType
      ]
  UnexpectedRecordField {unexpectedFieldName, fieldType, recordWithoutField, recordWithField} ->
    Pr.lines
      [ Pr.wrap "I didn't expect this record: ",
        "",
        annotatedAsErrorSite src recordWithField,
        "",
        "to have the field",
        Pr.indentN 2 $
          ( style Type1 $
              (Text.unpack unexpectedFieldName)
                <> ": "
                <> (renderType' env fieldType)
          ),
        "",
        "because it should have the type:",
        Pr.indentN 2 $
          ( Pr.lines
              [ "",
                style Type1 (renderType' env recordWithoutField),
                ""
              ]
          ),
        "",
        Pr.wrap "derived from here: ",
        "",
        annotatedAsStyle Type2 src recordWithoutField
      ]
  PatternMatchedMissingField {matchedFieldName, recordPatternLoc, scrutineeRecordType} ->
    Pr.lines
      [ Pr.wrap $
          "This record has no field called "
            <> style ErrorSite (Text.unpack matchedFieldName)
            <> " here:",
        "",
        annotatedAsErrorSite src recordPatternLoc,
        "",
        "It has type:",
        Pr.indentN 2 (style Type1 (renderType' env scrutineeRecordType)),
        ""
      ]
  RecordPatternMatchOnNonRecordType {recordPatternLoc, scrutineeNonRecordType} ->
    Pr.lines
      [ Pr.wrap "This isn't a record, so there are no fields to read from it:",
        "",
        annotatedAsErrorSite src recordPatternLoc,
        "",
        "It has type:",
        Pr.indentN 2 (style Type1 (renderType' env scrutineeNonRecordType)),
        ""
      ]
  Other (C.cause -> C.HandlerOfUnexpectedType loc typ) ->
    Pr.lines
      [ Pr.wrap "The handler used here",
        "",
        annotatedAsErrorSite src loc,
        Pr.wrap $
          "has type "
            <> stylePretty ErrorSite (Pr.group (renderType' env typ))
            <> "but I'm expecting a function of the form"
            <> Pr.group (Pr.blue (renderType' env exHandler) <> ".")
      ]
    where
      exHandler :: C.Type v loc
      exHandler =
        fmap (const loc) $
          Type.arrow
            ()
            ( Type.apps'
                (Type.ref () Type.effectRef)
                [Type.var () (Var.named "e"), Type.var () (Var.named "a")]
            )
            (Type.var () (Var.named "o"))
  Other (C.cause -> C.PatternArityMismatch loc typ num) ->
    Pr.lines
      [ Pr.wrap "This pattern has the wrong number of arguments",
        "",
        annotatedAsErrorSite src loc,
        "The constructor has type ",
        "",
        Pr.indentN 2 (stylePretty Type1 (Pr.group (renderType' env typ))),
        "",
        "but you supplied " <> (Pr.shown num) <> " arguments."
      ]
  Other note ->
    mconcat
      [ "Sorry, you hit an error we didn't make a nice message for yet.\n\n",
        "Here is a summary of the Note:\n",
        summary note
      ]
  where
    preambleRightNameWrongType pl =
      Pr.paragraphyText
        ( mconcat
            [ "I found ",
              pl "a term" "some terms",
              " in scope with ",
              pl "a " "",
              "matching name",
              pl "" "s",
              " but ",
              pl "a " "",
              "different type",
              pl "" "s",
              ". ",
              "If ",
              pl "this" "one of these",
              " is what you meant, try using its full name:"
            ]
        )
        <> "\n\n"
    preambleSimilarNameRightType pl =
      Pr.paragraphyText
        ( mconcat
            [ "I found ",
              pl "a term" "some terms",
              " in scope with ",
              pl "a " "",
              "matching type",
              pl "" "s",
              " but ",
              pl "a " "",
              "different name",
              pl "" "s",
              ". ",
              "Was ",
              pl "this" "any of these",
              " what you wanted?\n\n"
            ]
        )
    preambleDifferentNameWrongType pl =
      Pr.paragraphyText
        ( mconcat
            [ "I found ",
              pl "a term" "some terms",
              " in scope with ",
              pl "a " "",
              "similar name",
              pl "" "s",
              " but ",
              pl "a " "",
              "different type",
              pl "" "s",
              ". ",
              "Was ",
              pl "this" "any of these",
              " what you wanted?\n\n"
            ]
        )
    formatWrongs txt wrongs =
      let sz = length wrongs
          pl a b = if sz == 1 then a else b
       in mconcat [txt pl, intercalateMap "\n" (renderSuggestion env) wrongs]
    debugNoteLoc a = if Settings.debugNoteLoc then a else mempty
    debugSummary :: C.ErrorNote v loc -> Pretty ColorText
    debugSummary note =
      if Settings.debugNoteSummary then summary note else mempty
    summary :: C.ErrorNote v loc -> Pretty ColorText
    summary note =
      mconcat
        [ "\n",
          "  simple cause:\n",
          "    ",
          simpleCause (C.cause note),
          "\n"
          -- This can be very slow to print in large file. This was taking several minutes to print out the path in a file when the error occurred deep in the file after many other let bindings - stew
          --    , case toList (C.path note) of
          --      [] -> "  path: (empty)\n"
          --      l  -> "  path:\n" <> mconcat (simplePath <$> l)
        ]
    --   simplePath :: C.PathElement v loc -> Pretty ColorText
    --   simplePath e = "    " <> simplePath' e <> "\n"
    --   simplePath' :: C.PathElement v loc -> Pretty ColorText
    --   simplePath' = \case
    --     C.InSynthesize e -> "InSynthesize e=" <> renderTerm env e
    --     C.InEquate t1 t2 ->
    --       "InEquate t1=" <> renderType' env t1 <>
    --       ", t2=" <> renderType' env t2
    --     C.InSubtype t1 t2 ->
    --       "InSubtype t1=" <> renderType' env t1 <> ", t2=" <> renderType' env t2
    --     C.InCheck e t ->
    --       "InCheck e=" <> renderTerm env e <> "," <> " t=" <> renderType' env t
    --     C.InInstantiateL v t ->
    --       "InInstantiateL v=" <> renderVar v <> ", t=" <> renderType' env t
    --     C.InInstantiateR t v ->
    --       "InInstantiateR t=" <> renderType' env t <> " v=" <> renderVar v
    --     C.InSynthesizeApp t e n ->
    --       "InSynthesizeApp t="
    --         <> renderType' env t
    --         <> ", e="
    --         <> renderTerm env e
    --         <> ", n="
    --         <> fromString (show n)
    --     C.InFunctionCall vs f ft es ->
    --       "InFunctionCall vs=["
    --         <> commas renderVar vs
    --         <> "]"
    --         <> ", f="
    --         <> renderTerm env f
    --         <> ", ft="
    --         <> renderType' env ft
    --         <> ", es=["
    --         <> commas (renderTerm env) es
    --         <> "]"
    --     C.InIfCond        -> "InIfCond"
    --     C.InIfBody loc    -> "InIfBody thenBody=" <> annotatedToEnglish loc
    --     C.InAndApp        -> "InAndApp"
    --     C.InOrApp         -> "InOrApp"
    --     C.InVectorApp loc -> "InVectorApp firstTerm=" <> annotatedToEnglish loc
    --     C.InMatch     loc -> "InMatch firstBody=" <> annotatedToEnglish loc
    --     C.InMatchGuard    -> "InMatchGuard"
    --     C.InMatchBody     -> "InMatchBody"
    simpleCause :: C.Cause v loc -> Pretty ColorText
    simpleCause = \case
      C.UncoveredPatterns loc tms ->
        mconcat
          [ "Incomplete pattern matches:\n",
            annotatedAsErrorSite src loc,
            "\n\n",
            "Uncovered cases:\n"
          ]
          <> Pr.sep "\n" (map (\x -> Pr.lit (renderPattern env x)) (Nel.toList tms))
      C.RedundantPattern loc ->
        mconcat
          [ "Redundant pattern match: ",
            "\n",
            annotatedAsErrorSite src loc
          ]
      C.InaccessiblePattern loc ->
        mconcat
          [ "Inaccessible pattern match: ",
            "\n",
            annotatedAsErrorSite src loc
          ]
      C.TypeMismatch c ->
        mconcat ["TypeMismatch\n", "  context:\n", renderContext env c]
      C.HandlerOfUnexpectedType loc typ ->
        mconcat ["HandlerOfUnexpectedType\n", Pr.shown loc, "type:\n", renderType' env typ]
      C.RunWatchTypeMismatch loc typ ->
        mconcat ["RunWatchTypeMismatch\n", annotatedAsErrorSite src loc, "type:\n", renderType' env typ]
      C.IllFormedType c ->
        mconcat ["IllFormedType\n", "  context:\n", renderContext env c]
      C.UnguardedLetRecCycle vs _ts ->
        "Unguarded cycle of definitions: "
          <> foldMap renderVar vs
      C.UnknownSymbol loc v ->
        mconcat
          [ "UnknownSymbol: ",
            annotatedToEnglish loc,
            " " <> renderVar v,
            "\n\n",
            annotatedAsErrorSite src loc
          ]
      C.UnknownTerm loc v suggestions typ ->
        mconcat
          [ "UnknownTerm: ",
            annotatedToEnglish loc,
            " ",
            renderVar v,
            "\n\n",
            annotatedAsErrorSite src loc,
            "Suggestions: ",
            mconcat (renderSuggestion env <$> suggestions),
            "\n\n",
            "Type: ",
            renderType' env typ
          ]
      C.AbilityCheckFailure ambient requested c ->
        mconcat
          [ "AbilityCheckFailure: ",
            "ambient={",
            commas (renderType' env) ambient,
            "} requested={",
            commas (renderType' env) requested,
            "}\n",
            renderContext env c
          ]
      C.AbilityEqFailure left right c ->
        mconcat
          [ "AbilityEqFailure: ",
            "lhs={",
            commas (renderType' env) left,
            "} rhs={",
            commas (renderType' env) right,
            "}\n",
            renderContext env c
          ]
      C.EffectConstructorWrongArgCount e a r ->
        mconcat
          [ "EffectConstructorWrongArgCount:",
            "  expected=",
            (fromString . show) e,
            ", actual=",
            (fromString . show) a,
            ", reference=",
            showConstructor env r
          ]
      C.MalformedEffectBind ctorType ctorResult es ->
        mconcat
          [ "MalformedEffectBind: ",
            "  ctorType=",
            renderType' env ctorType,
            "  ctorResult=",
            renderType' env ctorResult,
            "  effects=",
            fromString (show es)
          ]
      C.PatternArityMismatch loc typ args ->
        mconcat
          [ "PatternArityMismatch:\n",
            "  loc=",
            annotatedToEnglish loc,
            "\n",
            "  typ=",
            renderType' env typ,
            "\n",
            "  args=",
            fromString (show args),
            "\n"
          ]
      C.KindInferenceFailure _ -> "kind inference failure"
      C.DuplicateDefinitions vs ->
        let go :: (v, NESet loc) -> Pretty (AnnotatedText a)
            go (v, locs) =
              "["
                <> renderVar v
                <> mconcat (intersperse " : " $ annotatedToEnglish <$> toList locs)
                <> "]"
         in "DuplicateDefinitions:" <> mconcat (go <$> Nel.toList vs)
      C.ConcatPatternWithoutConstantLength loc typ ->
        mconcat
          [ "ConcatPatternWithoutConstantLength:\n",
            "  loc=",
            annotatedToEnglish loc,
            "\n",
            "  typ=",
            renderType' env typ,
            "\n"
          ]
      C.DataEffectMismatch actual rf _ ->
        mconcat
          [ "DataEffectMismatch:\n",
            case actual of
              C.Data -> "  data type used as effect"
              C.Effect -> "  ability used as data type",
            "\n",
            "  reference=",
            showTypeRef env rf
          ]
      C.MissingRecordField fieldName expectedFieldType recordMissingTheField expectedRecordType ->
        mconcat
          [ "Expected this record: ",
            renderType'
              env
              recordMissingTheField,
            "\n",
            "to have the field: \n",
            Pr.indent "  " $
              fromString (Text.unpack fieldName)
                <> " : "
                <> renderType' env expectedFieldType,
            "\n",
            "so it would match this record: \n",
            Pr.indent "  " $
              renderType' env expectedRecordType,
            "but it was missing."
          ]
      C.UnexpectedRecordField fieldName unexpectedFieldType actualRecordType expectedRecordType ->
        mconcat
          [ "Did not expect this record to have the field: \n",
            Pr.indent "  " $
              fromString (Text.unpack fieldName)
                <> " : "
                <> renderType' env unexpectedFieldType,
            "\n",
            "because it would not match the type of this record: \n",
            Pr.indent "  " $
              renderType' env expectedRecordType,
            "\n",
            "but it was present in this record: \n",
            Pr.indent "  " $
              renderType' env actualRecordType
          ]
      C.PatternMatchedMissingField fieldName fieldPat missingFieldTyp ->
        mconcat
          [ "PatternMatchedMissingField:\n",
            "  field=",
            Pr.text fieldName,
            "\n",
            "  loc=",
            annotatedToEnglish (Pattern.loc fieldPat),
            "\n",
            "  typ=",
            renderType' env missingFieldTyp
          ]
      C.RecordPatternMatchOnNonRecordType recordPat nonRecordTyp ->
        mconcat
          [ "RecordPatternMatchOnNonRecordType:\n",
            "  loc=",
            annotatedToEnglish (Pattern.loc recordPat),
            "\n",
            "  typ=",
            renderType' env nonRecordTyp
          ]

renderCompilerBug ::
  (Var v, Annotated loc, Ord loc, Show loc) =>
  Env ->
  String ->
  C.CompilerBug v loc ->
  Pretty ColorText
renderCompilerBug env _src bug = mconcat $ case bug of
  C.UnknownDecl sort rf _decls ->
    [ "UnknownDecl:\n",
      case sort of
        C.Data -> "  data type"
        C.Effect -> "  ability",
      "\n",
      "  reference = ",
      showTypeRef env rf
    ]
  C.UnknownConstructor sort (ConstructorReference rf i) _decl ->
    [ "UnknownConstructor:\n",
      case sort of
        C.Data -> "  data type\n"
        C.Effect -> "  ability\n",
      "  reference = ",
      showTypeRef env rf,
      "\n",
      "  constructor index = ",
      fromString (show i)
    ]
  C.UndeclaredTermVariable v ctx ->
    [ "UndeclaredTermVariable:\n  ",
      fromString $ renderVar' env ctx v
    ]
  C.RetractFailure elem ctx ->
    [ "RetractFailure:\n",
      fromString $ show elem,
      fromString $ show ctx
    ]
  C.EmptyLetRec tm ->
    [ "EmptyLetRec:\n",
      renderTerm env tm
    ]
  C.PatternMatchFailure -> ["PatternMatchFailure"]
  C.EffectConstructorHadMultipleEffects es ->
    [ "EffectConstructorHadMultipleEffects:\n  ",
      renderType' env es
    ]
  C.FreeVarsInTypeAnnotation vs ->
    [ "FreeVarsInTypeAnnotation:\n  ",
      intercalateMap ", " renderVar (toList vs)
    ]
  C.UnannotatedReference rf ->
    [ "UnannotatedReference:\n",
      showTypeRef env rf -- term/type shouldn't matter, since unknown
    ]
  C.MalformedPattern p ->
    [ "MalformedPattern:\n",
      fromString $ show p
    ]
  C.UnknownTermReference rf ->
    [ "UnknownTermReference:\n",
      showTermRef env (Ref rf)
    ]
  C.UnknownExistentialVariable v ctx ->
    [ "UnknownExistentialVariable:\n",
      fromString $ renderVar' env ctx v
    ]
  C.IllegalContextExtension ctx el str ->
    [ "IllegalContextExtension:\n",
      "  context:\n    ",
      fromString $ show ctx,
      "  element:\n    ",
      fromString $ show el,
      fromString str
    ]
  C.OtherBug str -> ["OtherBug:\n", fromString str]

renderContext ::
  (Var v, Ord loc) => Env -> C.Context v loc -> Pretty (AnnotatedText a)
renderContext env ctx =
  "  Γ\n    "
    <> getDual (intercalateMap (Dual "\n    ") (Dual . showElem ctx) (C.elements ctx))
  where
    shortName :: (Var v, IsString loc) => v -> loc
    shortName = fromString . Text.unpack . Var.name
    showElem ::
      (Var v, Ord loc) =>
      C.Context v loc ->
      C.Element v loc ->
      Pretty (AnnotatedText a)
    showElem _ctx (C.Var v) = case v of
      TypeVar.Universal x -> "@" <> renderVar x
      e -> Pr.shown e
    showElem ctx (C.Solved _ v (Type.Monotype t)) =
      "'" <> shortName v <> " = " <> renderType' env (C.apply ctx t)
    showElem ctx (C.Ann v _ t) =
      shortName v <> " : " <> renderType' env (C.apply ctx t)
    showElem ctx (C.Refined v t) =
      shortName v <> " ~ " <> renderType' env (C.apply ctx t)
    showElem _ (C.Inconsistent _) = "⊥"
    showElem _ (C.Marker v) = "|" <> shortName v <> "|"

renderTerm :: (IsString s, Var v) => Env -> Term.Term' (TypeVar.TypeVar loc0 v) v loc1 -> s
renderTerm env e =
  fromString (Text.unpack $ Color.toPlain $ TermPrinter.pretty' 80 env (TypeVar.lowerTerm e))

renderPattern :: Env -> Pattern ann -> ColorText
renderPattern env =
  Pr.render 0
    . Pr.syntaxToColor
    . fst
    . TermPrinter.prettyPattern env TermPrinter.emptyAc Precedence.Annotation placeholders
  where
    -- `prettyPattern` draws a name from this list for every `Pattern.Var` it
    -- meets and errors if it runs dry. Callers here render patterns that came
    -- from the coverage checker, which uses `Unbound` rather than `Var`, but
    -- an empty list would turn any future var-bearing pattern into a crash.
    placeholders :: [Symbol]
    placeholders = Var.named . ("_p" <>) . tShow <$> [(0 :: Int) ..]

-- | renders a type with no special styling
renderType' :: (IsString s, Var v) => Env -> Type v loc -> s
renderType' env = fromString . Text.unpack . Pr.toPlain defaultWidth . renderType env (const id)

-- | A note for a mismatch between a type the file defines and the codebase's type of the same name (shown with its hash,
-- as @Shape#qns7gmlrq1@): the thing applied comes from the codebase and still uses the old type.
shadowedTypeTip :: Pretty ColorText -> Pretty ColorText -> Pretty ColorText -> Pretty ColorText
shadowedTypeTip applied found expected =
  case (Text.breakOn "#" (plain found), Text.breakOn "#" (plain expected)) of
    ((name, ""), (name', hash)) | name == name', not (Text.null hash) -> tip name (name' <> hash)
    ((name, hash), (name', "")) | name == name', not (Text.null hash) -> tip name (name <> hash)
    _ -> mempty
  where
    plain = Pr.toPlain defaultWidth
    tip name hashed =
      Pr.lines
        [ "",
          Pr.wrap $
            "Note: "
              <> Pr.backticked (fromString (Text.unpack hashed))
              <> "is the codebase's"
              <> Pr.backticked' (fromString (Text.unpack name)) ","
              <> "and this file defines a new one."
              <> Pr.backticked applied
              <> "comes from the codebase and uses the old one. To use it here, add its definition to this file too, unchanged"
              <> "(`update` will rebuild it on the new type), or leave the code that uses it out of the file.",
          ""
        ]

-- | The same note for an ability the file redefines, when the request shows the codebase's hash.
shadowedAbilityTip :: Pretty ColorText -> Pretty ColorText
shadowedAbilityTip requested =
  case Text.breakOn "#" (Pr.toPlain defaultWidth requested) of
    (name, hash)
      | not (Text.null name),
        not (Text.null hash) ->
          Pr.lines
            [ "",
              Pr.wrap $
                "Note: "
                  <> Pr.backticked (fromString (Text.unpack (name <> hash)))
                  <> "is the codebase's"
                  <> Pr.backticked' (fromString (Text.unpack name)) ","
                  <> "and this file defines a new one. A definition from the codebase that uses the old one is being"
                  <> "called here. To use it, add its definition to this file too, unchanged (`update` will rebuild it on the new"
                  <> "ability), or leave the code that uses it out of the file.",
              ""
            ]
    _ -> mempty

-- | `f` may do some styling based on `loc`.
-- | You can pass `(const id)` if no styling is needed, or call `renderType'`.
renderType ::
  (Var v) =>
  Env ->
  (loc -> Pretty (AnnotatedText a) -> Pretty (AnnotatedText a)) ->
  Type v loc ->
  Pretty (AnnotatedText a)
renderType env f t = renderType0 env f (0 :: Int) (cleanup t)
  where
    cleanup t = Type.removeEmptyEffects (Type.removePureEffects False t)
    wrap :: (IsString a, Semigroup a) => a -> a -> Bool -> a -> a
    wrap start end test s = if test then start <> s <> end else s
    paren = wrap "(" ")"
    curly = wrap "{" "}"
    renderType0 env f p t = f (ABT.annotation t) $ case t of
      Type.Ref' r -> showTypeRef env r
      -- A leading chain of 'ImplicitArrow's renders as a @=>@
      -- constraint context. Walk the spine to collect every leading
      -- constraint, emit them as a single @=>@ tuple (single
      -- constraints print bare; two or more print as a parenthesised
      -- comma list), then recurse on the conclusion. The conclusion
      -- is rendered at precedence 0 so it is /not/ parenthesised:
      -- @=>@ binds looser than @->@. Mirrors the helper in
      -- @TypePrinter.hs@.
      _
        | (cs@(_ : _), conclusion) <- splitImplicitConstraints t ->
            let renderedCs = case cs of
                  [c] -> go 0 c
                  _ -> "(" <> commas (go 0) cs <> ")"
             in paren (p >= 1) $ renderedCs <> " => " <> go 0 conclusion
      Type.Arrow' i (Type.Effect1' e o) ->
        paren (p >= 2) $ go 2 i <> " ->{" <> go 1 e <> "} " <> go 1 o
      Type.Arrow' i o -> paren (p >= 2) $ go 2 i <> " -> " <> go 1 o
      Type.Ann' t k -> paren True $ go 1 t <> " : " <> renderKind k
      TupleType' ts -> paren True $ commas (go 0) ts
      Type.Apps' (Type.Ref' (R.Builtin "Sequence")) [arg] ->
        "[" <> go 0 arg <> "]"
      Type.Apps' f' args -> paren (p >= 3) $ spaces (go 3) (f' : args)
      Type.Effects' es -> curly (p >= 3) $ commas (go 0) es
      Type.Effect' es t -> case es of
        [] -> go p t
        _ -> "{" <> commas (go 0) es <> "} " <> go 3 t
      Type.Effect1' e t -> paren (p >= 3) $ "{" <> go 0 e <> "}" <> go 3 t
      Type.ForallsNamed' vs body ->
        paren (p >= 1) $
          if not Settings.debugRevealForalls
            then go 0 body
            else "forall " <> spaces renderVar vs <> " . " <> go 1 body
      Type.Var' v -> renderVar v
      Type.Record' fb fields ->
        let fbs = case fb of
              Type.HasExtraFields row -> " | " <> go 0 row
              Type.NoExtraFields -> ""
         in curly
              (p >= 3)
              "{"
              <> commas
                ( \(label, fieldType) ->
                    fromString (Text.unpack label) <> ": " <> go 0 fieldType
                )
                (Map.toList fields)
              <> fbs
              <> "}"
      _ -> error $ "pattern match failure in PrintError.renderType " ++ show t
      where
        go = renderType0 env f

renderSuggestion :: (IsString s, Semigroup s, Var v) => Env -> C.Suggestion v loc -> s
renderSuggestion env sug =
  renderTerm env term
    <> " : "
    <> renderType' env (C.suggestionType sug)
  where
    term =
      case C.suggestionReplacement sug of
        C.ReplacementRef ref -> Term.fromReferent () ref
        C.ReplacementVar v -> Term.var () v

spaces :: (IsString a, Monoid a) => (b -> a) -> [b] -> a
spaces = intercalateMap " "

commas :: (IsString a, Monoid a) => (b -> a) -> [b] -> a
commas = intercalateMap ", "

-- | Walk the leading chain of 'Type.ImplicitArrow's, returning the
-- list of constraint types and the conclusion. @(C1, C2) => T@ is
-- encoded as @ImplicitArrow C1 (ImplicitArrow C2 T)@; this peels the
-- chain so the error renderer can emit it as a single @=>@ context.
-- Mirrors 'Unison.Syntax.TypePrinter.splitImplicitConstraints'.
splitImplicitConstraints :: Type.Type v loc -> ([Type.Type v loc], Type.Type v loc)
splitImplicitConstraints t = case t of
  Type.ImplicitArrow' c rest ->
    let (cs, conclusion) = splitImplicitConstraints rest
     in (c : cs, conclusion)
  _ -> ([], t)

renderVar :: (IsString a, Var v) => v -> a
renderVar = fromString . Text.unpack . Var.name

renderVar' :: (Var v, Annotated a) => Env -> C.Context v a -> v -> String
renderVar' env ctx v = case C.lookupSolved ctx v of
  Nothing -> "unsolved"
  Just t -> renderType' env $ Type.getPolytype t

prettyVar :: (Var v) => v -> Pretty ColorText
prettyVar = Pr.text . Var.name

renderKind :: Kind -> Pretty (AnnotatedText a)
renderKind Kind.Star = "*"
renderKind (Kind.Arrow k1 k2) = renderKind k1 <> " -> " <> renderKind k2

showTermRef :: (IsString s) => Env -> Referent -> s
showTermRef env r = fromString . Text.unpack . HQ.toText $ PPE.termName env r

showTypeRef :: (IsString s) => Env -> R.Reference -> s
showTypeRef env r = fromString . Text.unpack . HQ.toText $ PPE.typeName env r

-- todo: do something different/better if cid not found
showConstructor :: (IsString s) => Env -> ConstructorReference -> s
showConstructor env r =
  fromString . Text.unpack . HQ.toText $
    PPE.patternName env r

_posToEnglish :: (IsString s) => L.Pos -> s
_posToEnglish (L.Pos l c) =
  fromString $ "Line " ++ show l ++ ", Column " ++ show c

rangeForToken :: L.Token a -> Range
rangeForToken t = Range (L.start t) (L.end t)

rangeToEnglish :: (IsString s) => Range -> s
rangeToEnglish (Range (L.Pos l c) (L.Pos l' c')) =
  fromString $
    let showColumn = True
     in if showColumn
          then
            if l == l'
              then
                if c == c'
                  then "line " ++ show l ++ ", column " ++ show c
                  else "line " ++ show l ++ ", columns " ++ show c ++ "-" ++ show c'
              else
                "line "
                  ++ show l
                  ++ ", column "
                  ++ show c
                  ++ " through "
                  ++ "line "
                  ++ show l'
                  ++ ", column "
                  ++ show c'
          else
            if l == l'
              then "line " ++ show l
              else "lines " ++ show l ++ "—" ++ show l'

annotatedToEnglish :: (Annotated a, IsString s, Semigroup s) => a -> s
annotatedToEnglish a = case ann a of
  Intrinsic -> "<intrinsic>"
  External -> "<external>"
  GeneratedFrom a -> "generated from: " <> annotatedToEnglish a
  Synthetic a -> "synthesized at: " <> annotatedToEnglish a
  Lowered a -> annotatedToEnglish a
  Ann start end -> rangeToEnglish $ Range start end

rangeForAnnotated :: (Annotated a) => a -> Maybe Range
rangeForAnnotated a = case ann a of
  Intrinsic -> Nothing
  External -> Nothing
  GeneratedFrom a -> rangeForAnnotated a
  Synthetic a -> rangeForAnnotated a
  Lowered a -> rangeForAnnotated a
  Ann start end -> Just $ Range start end

-- | The most specific source location to point an editor at for a given type
-- error: a location carried directly by the error's cause when there is one,
-- otherwise the innermost subterm the typechecker was looking at. Used to render
-- a clickable `file:line:col` reference in the CLI.
rangeForErrorNote :: (Annotated loc, Semigroup loc) => C.ErrorNote v loc -> Maybe Range
rangeForErrorNote note =
  causeRange (C.cause note) <|> (rangeForAnnotated =<< C.innermostErrorTerm note)
  where
    -- The primary location for each cause is the one the LSP's diagnostics use (Unison.LSP.FileAnalysis).
    causeRange = \case
      C.TypeMismatch _ -> Nothing
      C.IllFormedType _ -> Nothing
      C.UnknownSymbol loc _ -> rangeForAnnotated loc
      C.UnknownTerm loc _ _ _ -> rangeForAnnotated loc
      C.AbilityCheckFailure _ _ _ -> Nothing
      C.AbilityEqFailure _ _ _ -> Nothing
      C.EffectConstructorWrongArgCount _ _ _ -> Nothing
      C.MalformedEffectBind _ _ _ -> Nothing
      C.PatternArityMismatch loc _ _ -> rangeForAnnotated loc
      C.DuplicateDefinitions ((_, locs) Nel.:| _) -> rangeForAnnotated (NES.findMin locs)
      C.UnguardedLetRecCycle _ defns -> rangeForAnnotated . ABT.annotation . snd =<< listToMaybe defns
      C.ConcatPatternWithoutConstantLength loc _ -> rangeForAnnotated loc
      C.HandlerOfUnexpectedType loc _ -> rangeForAnnotated loc
      C.DataEffectMismatch _ _ decl -> rangeForAnnotated (DD.annotation decl)
      C.UncoveredPatterns loc _ -> rangeForAnnotated loc
      C.RedundantPattern loc -> rangeForAnnotated loc
      C.KindInferenceFailure ke -> rangeForAnnotated (KindInference.lspLoc ke)
      C.InaccessiblePattern loc -> rangeForAnnotated loc
      C.RunWatchTypeMismatch loc _ -> rangeForAnnotated loc
      C.MissingRecordField _ _ recordWithoutField _ -> rangeForAnnotated (ABT.annotation recordWithoutField)
      C.UnexpectedRecordField _ _ _ recordWithField -> rangeForAnnotated (ABT.annotation recordWithField)
      C.PatternMatchedMissingField _ pat _ -> rangeForAnnotated (Pattern.loc pat)
      C.RecordPatternMatchOnNonRecordType pat _ -> rangeForAnnotated (Pattern.loc pat)

-- | The source location to point an editor at for a typechecker warning.
rangeForWarn :: (Annotated loc) => C.Warn v loc -> Maybe Range
rangeForWarn = \case
  C.AbilityConcreteSubset _ _ tm _ -> rangeForAnnotated tm

showLexerOutput :: Bool
showLexerOutput = False

renderNoteAsANSI ::
  (Var v, Annotated a, Show a, Ord a) =>
  Pr.Width ->
  Env ->
  String ->
  Note v a ->
  Text
renderNoteAsANSI w e s = Pr.toANSI w . printNoteWithSource e s

renderParseErrorAsANSI :: (Var v) => Pr.Width -> String -> Parser.Err v -> Text
renderParseErrorAsANSI w src = Pr.toANSI w . prettyParseError src

printNoteWithSource ::
  (Var v, Annotated a, Show a, Ord a) =>
  Env ->
  String ->
  Note v a ->
  Pretty ColorText
printNoteWithSource env _s (TypeInfo n) = prettyTypeInfo n env
printNoteWithSource _env s (Parsing e) = prettyParseError s e
printNoteWithSource env s (TypeError e) = prettyTypecheckError e env s
printNoteWithSource _env _s (NameResolutionFailures _es) = undefined
printNoteWithSource _env s (UnknownSymbol v a) =
  fromString ("Unknown symbol `" ++ Text.unpack (Var.name v) ++ "`\n\n")
    <> annotatedAsErrorSite s a
printNoteWithSource env s (CompilerBug (Result.TypecheckerBug c)) =
  renderCompilerBug env s c
printNoteWithSource _env _s (CompilerBug c) =
  fromString $ "Compiler bug: " <> show c
printNoteWithSource env s (Result.UnresolvedImplicit loc goal err) =
  renderImplicitResolutionError env s loc goal err

-- | Render a 'GR.ResolveError' produced by implicit resolution. The
-- four primary categories ('NoGiven', 'Ambiguous', 'DepthExceeded',
-- 'Cycle') and the goal-metavar refinement ('UnresolvedMetavarInGoal')
-- each get a distinct, helpful header and supporting context.
-- NearMisses on 'NoGiven' show /why/ each candidate didn't work,
-- threading the same renderer recursively.
renderImplicitResolutionError ::
  forall v a.
  (Var v, Annotated a, Show a, Ord a) =>
  Env ->
  String ->
  a ->
  Type v a ->
  GR.ResolveError v a ->
  Pretty ColorText
renderImplicitResolutionError env src loc _goal err =
  Pr.lines
    [ headerFor err,
      "",
      annotatedAsErrorSite src loc,
      "",
      bodyFor err
    ]
  where
    -- Top-line summary, color-keyed to error category.
    headerFor :: GR.ResolveError v a -> Pretty ColorText
    headerFor = \case
      GR.NoGiven g _ ->
        Pr.wrap $
          "I couldn't find a "
            <> style ErrorSite "given"
            <> " for "
            <> style Type1 (renderType' env g)
            <> "."
      GR.Ambiguous g _ ->
        Pr.wrap $
          "I found multiple "
            <> style ErrorSite "given"
            <> " candidates for "
            <> style Type1 (renderType' env g)
            <> "; the choice is ambiguous."
      GR.DepthExceeded _ ->
        Pr.wrap $
          "Implicit resolution gave up: the chain "
            <> "exceeded the maximum depth."
      GR.Cycle _ ->
        Pr.wrap $
          "Implicit resolution detected a "
            <> style ErrorSite "cycle"
            <> " between givens."
      GR.UnresolvedMetavarInGoal g ->
        Pr.wrap $
          "I can't pick a "
            <> style ErrorSite "given"
            <> " for "
            <> style Type1 (renderType' env g)
            <> " because the goal type still contains an "
            <> "unsolved type variable. Add a type annotation "
            <> "and try again."

    -- Detail body — varies by category.
    bodyFor :: GR.ResolveError v a -> Pretty ColorText
    bodyFor = \case
      GR.NoGiven _ [] ->
        Pr.wrap "No matching givens are in scope."
      GR.NoGiven _ misses ->
        Pr.lines
          [ Pr.wrap "These candidates head-matched but their premises did not resolve:",
            "",
            Pr.indentN 2 (Pr.lines (map renderNearMiss misses))
          ]
      GR.Ambiguous _ candidates ->
        Pr.lines
          [ Pr.wrap "Candidates:",
            "",
            Pr.indentN 2 (Pr.lines (map renderCandidate candidates))
          ]
      GR.DepthExceeded chain ->
        Pr.lines
          [ Pr.wrap "The chain (truncated to the first few links):",
            "",
            Pr.indentN 2 (Pr.lines (map renderChainStep (truncateChain chain)))
          ]
      GR.Cycle chain ->
        Pr.lines
          [ Pr.wrap "The cycle (outermost first):",
            "",
            Pr.indentN 2 (Pr.lines (map renderChainStep chain))
          ]
      GR.UnresolvedMetavarInGoal _ ->
        Pr.wrap $
          "Implicit resolution needs a fully-determined goal type."

    renderNearMiss :: GR.NearMiss v a -> Pretty ColorText
    renderNearMiss (GR.NearMiss g why) =
      Pr.lines
        [ "- "
            <> style Identifier (givenLabelString g)
            <> ", failed because:",
          Pr.indentN 4 (renderNestedReason why)
        ]

    renderNestedReason :: GR.ResolveError v a -> Pretty ColorText
    renderNestedReason = \case
      GR.NoGiven g _ ->
        Pr.wrap $
          "no given for " <> style Type1 (renderType' env g)
      GR.Ambiguous g _ ->
        Pr.wrap $
          "ambiguous candidates for " <> style Type1 (renderType' env g)
      GR.DepthExceeded _ ->
        Pr.wrap "depth limit exceeded in this branch"
      GR.Cycle _ ->
        Pr.wrap "cycle detected in this branch"
      GR.UnresolvedMetavarInGoal g ->
        Pr.wrap $
          "goal type "
            <> style Type1 (renderType' env g)
            <> " contains an unresolved metavariable"

    renderCandidate :: GR.Given v a -> Pretty ColorText
    renderCandidate g = "- " <> style Identifier (givenLabelString g)

    -- Render the candidate using its surface name from the PPE
    -- rather than the raw reference text. @PPE.termName@ falls back
    -- to a hash-prefixed identifier when there's no name in scope,
    -- which is still preferable to the bare hash since it carries
    -- the kind of reference.
    givenLabelString :: GR.Given v a -> String
    givenLabelString g =
      Text.unpack . HQ.toText $ PPE.termName env (Referent.Ref (GR.givenName g))

    renderChainStep :: Type v a -> Pretty ColorText
    renderChainStep t = "- " <> style Type1 (renderType' env t)

    -- Show at most ~12 chain steps (head + tail) to keep depth-exceeded
    -- diagnostics readable.
    truncateChain :: [Type v a] -> [Type v a]
    truncateChain xs
      | length xs <= 12 = xs
      | otherwise =
          let (front, back) = splitAt 6 xs
              tail6 = drop (length back - 6) back
           in front ++ tail6

_printPosRange :: String -> L.Pos -> L.Pos -> String
_printPosRange s (L.Pos startLine startCol) _end =
  -- todo: multi-line ranges
  -- todo: ranges
  _printArrowsAtPos s startLine startCol

_printArrowsAtPos :: String -> Int -> Int -> String
_printArrowsAtPos s line column =
  let lineCaret s i = s ++ if i == line then "\n" ++ columnCaret else ""
      columnCaret = replicate (column - 1) '-' ++ "^"
      source = unlines (uncurry lineCaret <$> lines s `zip` [1 ..])
   in source

-- Wow, epic view pattern for picking out a lexer error
pattern LexerError :: [L.Token L.Lexeme] -> L.Err -> Maybe (P.ErrorItem (L.Token L.Lexeme))
pattern LexerError ts e <- Just (P.Tokens (firstLexerError -> Just (ts, e)))

firstLexerError :: (Foldable t) => t (L.Token L.Lexeme) -> Maybe ([L.Token L.Lexeme], L.Err)
firstLexerError ts =
  find (const True) [(toList ts, e) | (L.payload -> L.Err e) <- toList ts]

prettyParseError ::
  forall v.
  (Var v) =>
  String ->
  Parser.Err v ->
  Pretty ColorText
prettyParseError s e =
  mconcat (fst <$> renderParseErrors s e) <> lexerOutput
  where
    lexerOutput :: Pretty (AnnotatedText a)
    lexerOutput =
      if showLexerOutput
        then "\nLexer output:\n" <> fromString (L.debugPreParse' s)
        else mempty

renderParseErrors ::
  forall v.
  (Var v) =>
  String ->
  Parser.Err v ->
  [(Pretty ColorText, [Range])]
renderParseErrors s = \case
  P.TrivialError _ (LexerError ts e) _ -> [(go e, ranges)]
    where
      ranges = rangeForToken <$> ts
      excerpt = showSource s ((\r -> (r, ErrorSite)) <$> ranges)
      go = \case
        L.UnexpectedDelimiter s ->
          "I found a "
            <> style ErrorSite (fromString s)
            <> " here, but I didn't see a list or tuple that it might be a separator for.\n\n"
            <> excerpt
        L.CloseWithoutMatchingOpen open close ->
          "I found a closing "
            <> style ErrorSite (fromString close)
            <> " here without a matching "
            <> style ErrorSite (fromString open)
            <> ".\n\n"
            <> excerpt
        L.ReservedWordyId id ->
          Pr.lines
            [ "The identifier " <> quoteCode id <> " used here is a reserved keyword: ",
              "",
              excerpt,
              Pr.wrap $
                "You can avoid this problem either by renaming the identifier or wrapping it in backticks (like "
                  <> style Code ("`" <> id <> "`")
                  <> ")."
            ]
        L.InvalidSymbolyId id ->
          Pr.lines
            [ "The infix identifier " <> quoteCode id <> " isn’t valid syntax: ",
              "",
              excerpt,
              "Here are a few valid examples: "
                <> quoteCode "++"
                <> ", "
                <> quoteCode "Float./"
                <> ", and "
                <> quoteCode "List.map"
            ]
        L.ReservedSymbolyId id ->
          Pr.lines
            [ "The identifier " <> quoteCode id <> " is reserved by Unison and can't be used as an operator: ",
              "",
              excerpt
            ]
        L.InvalidBytesLiteral bs ->
          Pr.lines
            [ "This bytes literal isn't valid syntax: " <> style ErrorSite (fromString bs),
              "",
              excerpt,
              Pr.wrap $
                "I was expecting an even number of hexadecimal characters"
                  <> "(one of"
                  <> Pr.group (style Code "0123456789abcdefABCDEF" <> ")")
                  <> "after the"
                  <> Pr.group (style ErrorSite "0xs" <> ".")
                  <> "Underscores may be used as separators between hex digits (e.g."
                  <> Pr.group (style Code "0xsAA_BB" <> ").")
            ]
        L.InvalidHexLiteral ->
          Pr.lines
            [ "This number isn't valid syntax: ",
              "",
              excerpt,
              Pr.wrap $
                "I was expecting only hexidecimal characters"
                  <> "(one of"
                  <> Pr.group (style Code "0123456789abcdefABCDEF" <> ")")
                  <> "after the"
                  <> Pr.group (style ErrorSite "0x" <> ".")
            ]
        L.InvalidOctalLiteral ->
          Pr.lines
            [ "This number isn't valid syntax: ",
              "",
              excerpt,
              Pr.wrap $
                "I was expecting only octal characters"
                  <> "(one of"
                  <> Pr.group (style Code "01234567" <> ")")
                  <> "after the"
                  <> Pr.group (style ErrorSite "0o" <> ".")
            ]
        L.InvalidBinaryLiteral ->
          Pr.lines
            [ "This number isn't valid syntax: ",
              "",
              excerpt,
              Pr.wrap $
                "I was expecting only binary characters"
                  <> "(one of"
                  <> Pr.group (style Code "01" <> ")")
                  <> "after the"
                  <> Pr.group (style ErrorSite "0b" <> ".")
            ]
        L.InvalidShortHash h ->
          Pr.lines
            [ "Invalid hash: " <> style ErrorSite (fromString h),
              "",
              excerpt
            ]
        L.Both e1 e2 -> Pr.lines [go e1, "", go e2]
        L.UnknownLexeme -> Pr.lines ["I couldn't parse this.", "", excerpt]
        L.MissingFractional n ->
          Pr.lines
            [ "This number isn't valid syntax: ",
              "",
              excerpt,
              Pr.wrap $
                "I was expecting some digits after the "
                  <> quoteCode "."
                  <> ", for example: "
                  <> quoteCode (n <> "0")
                  <> "or"
                  <> Pr.group (quoteCode (n <> "1e37") <> ".")
            ]
        L.MissingExponent n ->
          Pr.lines
            [ "This number isn't valid syntax: ",
              "",
              excerpt,
              Pr.wrap $
                "I was expecting some digits for the exponent,"
                  <> "for example: "
                  <> Pr.group (quoteCode (n <> "37") <> ".")
            ]
        L.TextLiteralMissingClosingQuote _txt ->
          Pr.lines
            [ "This text is missing a closing quote:",
              "",
              excerpt
            ]
        L.InvalidEscapeCharacter c ->
          Pr.lines
            [ "This isn't a valid escape character: " <> style ErrorSite [c],
              "",
              excerpt,
              "",
              "I only know about the following escape characters:",
              "",
              let s ch = quoteCode (fromString $ "\\" <> [ch])
               in Pr.indentN 2 $ intercalateMap "," s (fst <$> L.escapeChars)
            ]
        L.LayoutError ->
          Pr.lines
            [ "I found an indentation error somewhere in here:",
              "",
              excerpt
            ]
        L.UnexpectedTokens msg ->
          Pr.lines
            [ "I got confused here:",
              "",
              excerpt,
              "",
              style ErrorSite msg
            ]
  P.TrivialError _errOffset unexpected expected ->
    let unexpectedTokens :: Maybe (Nel.NonEmpty (L.Token L.Lexeme))
        unexpectedTokenStrs :: Set String
        (unexpectedTokens, unexpectedTokenStrs) = case unexpected of
          Just (P.Tokens ts) ->
            Foldable.toList ts
              & fmap (L.displayLexeme . L.payload)
              & Set.fromList
              & (Just ts,)
          Just (P.Label ts) -> (mempty, Set.singleton $ Foldable.toList ts)
          Just (P.EndOfInput) -> (mempty, Set.singleton "end of input")
          Nothing -> (mempty, mempty)
        expectedTokenStrs :: Set String
        expectedTokenStrs =
          expected & foldMap \case
            (P.Tokens ts) ->
              Foldable.toList ts
                & fmap (L.displayLexeme . L.payload)
                & Set.fromList
            (P.Label ts) -> Set.singleton $ Foldable.toList ts
            (P.EndOfInput) -> Set.singleton "end of input"
        ranges = case unexpectedTokens of
          Nothing -> []
          Just ts -> rangeForToken <$> Foldable.toList ts
        excerpt = showSource s ((\r -> (r, ErrorSite)) <$> ranges)
        msg = L.formatTrivialError unexpectedTokenStrs expectedTokenStrs
        equalsHint
          | Set.member "=" unexpectedTokenStrs =
              [ "",
                Pr.wrap $
                  "Hint: Did you mean to use "
                    <> style Code "=="
                    <> " (equality check) instead of "
                    <> style Code "="
                    <> " (which introduces a definition)?"
              ]
          | otherwise = []
     in [ ( Pr.lines $
              [ "I got confused here:",
                "",
                excerpt,
                "",
                style ErrorSite msg
              ]
                <> equalsHint,
            ranges
          )
        ]
  P.FancyError _sp fancyErrors ->
    (go' <$> Set.toList fancyErrors)
  where
    go' :: P.ErrorFancy (Parser.Error v) -> (Pretty ColorText, [Range])
    go' (P.ErrorFail s) =
      ("The parser failed with this message:\n" <> fromString s, [])
    go' (P.ErrorIndentation ordering indent1 indent2) =
      let ranges = [] -- TODO: determine the source location from the offset position, which is the token offset maybe?
       in ( mconcat
              [ "The parser was confused by the indentation.\n",
                "It was expecting the reference level (",
                fromString (show indent1),
                ")\nto be ",
                fromString (show ordering),
                " than/to the actual level (",
                fromString (show indent2),
                ").\n"
              ],
            ranges
          )
    go' (P.ErrorCustom e) = go e
    errorVar v = style ErrorSite . fromString . Text.unpack $ Var.name v
    go :: Parser.Error v -> (Pretty ColorText, [Range])
    -- UseInvalidPrefixSuffix (Either (L.Token Name) (L.Token Name)) (Maybe [L.Token Name])
    go (Parser.PatternArityMismatch expected actual loc) = (msg, ranges)
      where
        ranges = maybeToList $ rangeForAnnotated loc
        msg =
          Pr.indentN 2 . Pr.callout "😶" $
            Pr.lines
              [ Pr.wrap $
                  "Not all the branches of this pattern matching have"
                    <> "the same number of arguments. I was assuming they'd all have "
                    <> Pr.hiBlue (Pr.shown expected)
                    <> "arguments (based on the previous patterns)"
                    <> "but this one has "
                    <> Pr.hiRed (Pr.shown actual)
                    <> "arguments:",
                annotatedAsErrorSite s loc
              ]
    go (Parser.FloatPattern loc) = (msg, ranges)
      where
        ranges = maybeToList $ rangeForAnnotated loc
        msg =
          Pr.indentN 2 . Pr.callout "😶" $
            Pr.lines
              [ Pr.wrap $
                  "Floating point pattern matching is disallowed. Instead,"
                    <> "it is recommended to test that a value is within"
                    <> "an acceptable error bound of the expected value.",
                annotatedAsErrorSite s loc
              ]
    go (Parser.PatternInFunctionDeclaration funcName loc) = (msg, ranges)
      where
        ranges = maybeToList $ rangeForAnnotated loc
        name = renderVar funcName
        msg =
          Pr.indentN 2 . Pr.callout "😶" $
            Pr.lines
              [ Pr.wrap $
                  "I found a pattern where I expected a variable name or `=`."
                    <> "Unison does not support pattern matching in function declarations.",
                "",
                annotatedAsErrorSite s loc,
                "",
                Pr.wrap $
                  "Use"
                    <> Pr.backticked "case"
                    <> "in the function body instead. For example:",
                "",
                Pr.indentN 4 . Pr.blue $
                  Pr.lines
                    [ name <> " arg = case arg of",
                      "  ... -> ..."
                    ]
              ]
    go (Parser.UseEmpty tok) = (msg, ranges)
      where
        ranges = [rangeForToken tok]
        msg =
          Pr.indentN 2 . Pr.callout "😶" $
            Pr.lines
              [ Pr.wrap $ "I was expecting something after the " <> Pr.hiRed "use" <> "keyword",
                "",
                tokenAsErrorSite s tok,
                useExamples
              ]
    go (Parser.UseInvalidPrefixSuffix prefix suffix) = (msg', ranges)
      where
        msg' :: Pretty ColorText
        msg' = Pr.indentN 2 . Pr.blockedCallout . Pr.lines $ msg
        (msg, ranges) = case (prefix, suffix) of
          (Left tok, Just _) ->
            ( [ Pr.wrap "The first argument of a `use` statement can't be an operator name:",
                "",
                tokenAsErrorSite s tok,
                useExamples
              ],
              [rangeForToken tok]
            )
          (tok0, Nothing) ->
            let tok = either id id tok0
                ranges = [rangeForToken tok]
                txts =
                  [ Pr.wrap $ "I was expecting something after " <> Pr.hiRed "here:",
                    "",
                    tokenAsErrorSite s tok,
                    case Name.parent (L.payload tok) of
                      Nothing -> useExamples
                      Just parent ->
                        Pr.wrap $
                          "You can write"
                            <> Pr.group
                              ( Pr.blue $
                                  "use "
                                    <> Pr.text (Name.toText (Name.makeRelative parent))
                                    <> " "
                                    <> Pr.text (Name.toText (Name.unqualified (L.payload tok)))
                              )
                            <> "to introduce "
                            <> Pr.backticked (Pr.text (Name.toText (Name.unqualified (L.payload tok))))
                            <> "as a local alias for "
                            <> Pr.backticked (Pr.text (Name.toText (L.payload tok)))
                  ]
             in (txts, ranges)
          (Right tok, _) ->
            ( [ -- this is unpossible but rather than bomb, nice msg
                "You found a Unison bug 🐞  here:",
                "",
                tokenAsErrorSite s tok,
                Pr.wrap $
                  "This looks like a valid `use` statement,"
                    <> "but the parser didn't recognize it. This is a Unison bug."
              ],
              [rangeForToken tok]
            )
    go (Parser.DisallowedAbsoluteName t) = (msg, ranges)
      where
        ranges = [rangeForToken t]
        msg :: Pretty ColorText
        msg =
          Pr.indentN 2 $
            Pr.fatalCallout $
              Pr.lines
                [ Pr.wrap $
                    "I don't currently support creating definitions that start with"
                      <> Pr.group (Pr.blue "'.'" <> ":"),
                  "",
                  tokenAsErrorSite s t,
                  Pr.wrap $ "Use " <> Pr.blue "help messages.disallowedAbsolute" <> "to learn more.",
                  ""
                ]
    go (Parser.DuplicateTypeNames ts) = (intercalateMap "\n\n" showDup ts, ranges)
      where
        ranges = ts >>= snd >>= toList . rangeForAnnotated
        showDup (v, locs) =
          "I found multiple types with the name "
            <> errorVar v
            <> ":\n\n"
            <> annotatedsStartingLineAsStyle ErrorSite s locs
    go (Parser.DuplicateTermNames ts) =
      (Pr.fatalCallout $ intercalateMap "\n\n" showDup ts, ranges)
      where
        ranges = ts >>= snd >>= toList . rangeForAnnotated
        showDup (v, locs) =
          Pr.lines
            [ Pr.wrap $
                "I found multiple bindings with the name " <> Pr.group (errorVar v <> ":"),
              annotatedsStartingLineAsStyle ErrorSite s locs
            ]
    go (Parser.TypeDeclarationErrors es) =
      let unknownTypes = [(v, a) | UF.UnknownType v a <- es]
          dupDataAndAbilities = [(v, a, a2) | UF.DupDataAndAbility v a a2 <- es]
          allAnns = (snd <$> unknownTypes) <> (foldMap (\(_, a1, a2) -> [a1, a2]) dupDataAndAbilities)
          allRanges = allAnns >>= maybeToList . rangeForAnnotated
          unknownTypesMsg =
            mconcat
              [ "I don't know about the type(s) ",
                intercalateMap ", " errorVar (nubOrd $ fst <$> unknownTypes),
                ":\n\n",
                annotatedsAsStyle ErrorSite s (snd <$> unknownTypes)
              ]
          dupDataAndAbilitiesMsg = intercalateMap "\n\n" dupMsg dupDataAndAbilities
          dupMsg (v, a, a2) =
            mconcat
              [ "I found two types called " <> errorVar v <> ":",
                "\n\n",
                annotatedsStartingLineAsStyle ErrorSite s [a, a2]
              ]
          msgs =
            if null unknownTypes
              then dupDataAndAbilitiesMsg
              else
                if null dupDataAndAbilities
                  then unknownTypesMsg
                  else unknownTypesMsg <> "\n\n" <> dupDataAndAbilitiesMsg
       in (msgs, allRanges)
    go (Parser.DidntExpectExpression _tok (Just t@(L.payload -> L.SymbolyId (HQ'.NameOnly name))))
      | name == Name.fromSegment (NameSegment "::") =
          let msg =
                mconcat
                  [ "This looks like the start of an expression here but I was expecting a binding.",
                    "\nDid you mean to use a single " <> quoteCode ":",
                    " here for a type signature?",
                    "\n\n",
                    tokenAsErrorSite s t
                  ]
           in (msg, [rangeForToken t])
    go (Parser.DidntExpectExpression tok _nextTok) =
      let msg =
            mconcat
              [ "This looks like the start of an expression here \n\n",
                tokenAsErrorSite s tok,
                "\nbut at the file top-level, I expect one of the following:",
                "\n",
                "\n  - A binding, like " <> t <> style Code " = 42" <> " OR",
                "\n                    " <> t <> style Code " : Nat",
                "\n                    " <> t <> style Code " = 42",
                "\n  - A watch expression, like "
                  <> style Code "> "
                  <> t
                  <> style
                    Code
                    " + 1",
                "\n  - An `ability` declaration, like "
                  <> style Code "unique ability Foo where ...",
                "\n  - A `type` declaration, like "
                  <> style Code "structural type Optional a = None | Some a",
                "\n"
              ]
       in (msg, [rangeForToken tok])
      where
        t = style Code (fromString (P.showTokens (Proxy @[L.Token L.Lexeme]) (pure tok)))
    go (Parser.ExpectedBlockOpen blockName tok@(L.payload -> L.Close)) =
      let msg =
            mconcat
              [ "I was expecting an indented block following the "
                  <> "`"
                  <> fromString blockName
                  <> "` keyword\n",
                "but instead found an outdent:\n\n",
                tokenAsErrorSite s tok -- todo: @aryairani why is this displaying weirdly?
              ]
       in (msg, [rangeForToken tok])
    go (Parser.ExpectedBlockOpen blockName tok) =
      let msg =
            mconcat
              [ "I was expecting an indented block following the "
                  <> "`"
                  <> fromString blockName
                  <> "` keyword\n",
                "but instead found this token:\n",
                tokenAsErrorSite s tok
              ]
       in (msg, [rangeForToken tok])
    go (Parser.SignatureNeedsAccompanyingBody tok) =
      let msg =
            mconcat
              [ "You provided a type signature, but I didn't find an accompanying\n",
                "binding after it.  Could it be a spelling mismatch?\n",
                tokenAsErrorSite s tok
              ]
       in (msg, [rangeForToken tok])
    go (Parser.EmptyBlock tok) =
      let msg =
            mconcat
              [ "I expected a block after this (",
                describeStyle ErrorSite,
                "), ",
                "but there wasn't one.  Maybe check your indentation:\n",
                tokenAsErrorSite s tok
              ]
       in (msg, [rangeForToken tok])
    go (Parser.EmptyWatch tok) =
      let msg =
            Pr.lines
              [ "I expected a non-empty watch expression and not just \">\"",
                "",
                annotatedAsErrorSite s tok
              ]
       in (msg, maybeToList $ rangeForAnnotated tok)
    go (Parser.UnknownId tok referents references) =
      let msg =
            Pr.lines
              [ if missing
                  then "I couldn't resolve the reference " <> style ErrorSite (Text.unpack (HQ.toText (L.payload tok))) <> "."
                  else "The reference " <> style ErrorSite (Text.unpack (HQ.toText (L.payload tok))) <> " was ambiguous.",
                "",
                tokenAsErrorSite s $ HQ.toText <$> tok,
                if missing
                  then "Make sure it's spelled correctly."
                  else "Try hash-qualifying the term you meant to reference."
              ]
       in (msg, [rangeForToken tok])
      where
        missing = Set.null referents && Set.null references
    go (Parser.UnknownTerm tok referents) =
      let msg =
            Pr.lines
              [ if Set.null referents
                  then "I couldn't find a term for " <> style ErrorSite (Text.unpack (HQ.toText (L.payload tok))) <> "."
                  else "The term reference " <> style ErrorSite (Text.unpack (HQ.toText (L.payload tok))) <> " was ambiguous.",
                "",
                tokenAsErrorSite s $ HQ.toText <$> tok,
                if missing
                  then "Make sure it's spelled correctly."
                  else "Try hash-qualifying the term you meant to reference."
              ]
       in (msg, [rangeForToken tok])
      where
        missing = Set.null referents
    go (Parser.UnknownType tok referents) =
      let msg =
            Pr.lines
              [ if Set.null referents
                  then "I couldn't find a type for " <> style ErrorSite (Text.unpack (HQ.toText (L.payload tok))) <> "."
                  else "The type reference " <> style ErrorSite (Text.unpack (HQ.toText (L.payload tok))) <> " was ambiguous.",
                "",
                tokenAsErrorSite s $ HQ.toText <$> tok,
                if missing
                  then "Make sure it's spelled correctly."
                  else "Try hash-qualifying the type you meant to reference."
              ]
       in (msg, [rangeForToken tok])
      where
        missing = Set.null referents
    go (Parser.ResolutionFailures failures) =
      -- TODO: We should likely output separate error messages, one for each resolution
      -- failure. This would involve adding a separate codepath for LSP error messages.
      let ranges = catMaybes (rangeForAnnotated . Names.getAnnotation <$> failures)
       in (Pr.border 2 . prettyResolutionFailures s $ failures, ranges)
    go (Parser.MissingTypeModifier keyword name) =
      let msg =
            Pr.lines
              [ Pr.wrap $
                  "I expected to see `structural` or `unique` at the start of this line:",
                "",
                tokensAsErrorSite s [void keyword, void name],
                Pr.wrap $
                  "Learn more about when to use `structural` vs `unique` in the Unison Docs: "
                    <> structuralVsUniqueDocsLink
              ]
       in (msg, rangeForToken <$> [void keyword, void name])
    go (Parser.TypeNotAllowed tok) =
      let msg =
            Pr.lines
              [ Pr.wrap "I expected to see a term here, but instead it’s a type:",
                "",
                tokenAsErrorSite s $ HQ.toText <$> tok
              ]
       in (msg, [rangeForToken tok])
    go (Parser.DuplicateRecordField ann1 ann2 name) =
      let msg =
            Pr.lines
              [ Pr.wrap $
                  "I found the field "
                    <> style ErrorSite (Text.unpack name)
                    <> " twice in the same record:",
                "",
                annotatedsAsErrorSite s [ann1, ann2],
                "",
                Pr.wrap "Each field can only be named once."
              ]
       in (msg, mapMaybe rangeForAnnotated [ann1, ann2])
    go (Parser.DuplicateBinders ann1 ann2 var) =
      let msg =
            Pr.lines
              [ Pr.wrap $
                  "I found the variable "
                    <> style ErrorSite (Var.nameStr var)
                    <> " bound twice in this pattern:",
                "",
                annotatedsAsErrorSite s [ann1, ann2],
                "",
                Pr.wrap "A variable can only be bound once in a pattern."
              ]
       in (msg, mapMaybe rangeForAnnotated [ann1, ann2])

annotatedAsErrorSite ::
  (Annotated a) => String -> a -> Pretty ColorText
annotatedAsErrorSite = annotatedAsStyle ErrorSite

annotatedAsStyle ::
  (Ord style, Annotated a) =>
  style ->
  String ->
  a ->
  Pretty (AnnotatedText style)
annotatedAsStyle style s ann =
  showSourceMaybes s [(,style) <$> rangeForAnnotated ann]

annotatedsAsErrorSite :: (Annotated a) => String -> [a] -> Pretty ColorText
annotatedsAsErrorSite = annotatedsAsStyle ErrorSite

annotatedsAsStyle :: (Annotated a) => Color -> String -> [a] -> Pretty ColorText
annotatedsAsStyle style src as =
  showSourceMaybes src [(,style) <$> rangeForAnnotated a | a <- as]

annotatedsStartingLineAsStyle ::
  (Annotated a) => Color -> String -> [a] -> Pretty ColorText
annotatedsStartingLineAsStyle style src as =
  showSourceMaybes
    src
    [(,style) <$> (startingLine <$> rangeForAnnotated a) | a <- as]

tokenAsErrorSite :: String -> L.Token a -> Pretty ColorText
tokenAsErrorSite src tok = showSource1 src (rangeForToken tok, ErrorSite)

tokensAsErrorSite :: String -> [L.Token a] -> Pretty ColorText
tokensAsErrorSite src ts =
  showSource src [(rangeForToken t, ErrorSite) | t <- ts]

showSourceMaybes ::
  (Ord a) => String -> [Maybe (Range, a)] -> Pretty (AnnotatedText a)
showSourceMaybes src annotations = showSource src $ catMaybes annotations

showSource :: (Ord a) => String -> [(Range, a)] -> Pretty (AnnotatedText a)
showSource src annotations =
  Pr.lit . AT.condensedExcerptToText 6 $
    AT.markup
      (fromString src)
      (Map.fromList annotations)

showSource1 :: (Ord a) => String -> (Range, a) -> Pretty (AnnotatedText a)
showSource1 src annotation = showSource src [annotation]

prettyTypecheckError ::
  (Var v, Ord loc, Show loc, Parser.Annotated loc) =>
  C.ErrorNote v loc ->
  Env ->
  String ->
  Pretty ColorText
prettyTypecheckError note env src =
  renderTypeError (typeErrorFromNote note) env src

prettyTypeInfo ::
  (Var v, Ord loc, Show loc, Parser.Annotated loc) =>
  C.InfoNote v loc ->
  Env ->
  Pretty ColorText
prettyTypeInfo n e =
  maybe "" (`renderTypeInfo` e) (typeInfoFromNote n)

intLiteralSyntaxTip ::
  C.Term v loc -> C.Type v loc -> Pretty ColorText
intLiteralSyntaxTip term expectedType = case (term, expectedType) of
  (Term.Nat' n, Type.Ref' r)
    | r == Type.intRef ->
        "\nTip: Use the syntax "
          <> style Type2 ("+" <> show n)
          <> " to produce an "
          <> style Type2 "Int"
          <> "."
  _ -> ""

-- | Pretty prints resolution failure annotations, including a table of disambiguation
-- suggestions.
prettyResolutionFailures ::
  forall a.
  (Annotated a, Ord a) =>
  -- | src
  String ->
  [Names.ResolutionFailure a] ->
  Pretty ColorText
prettyResolutionFailures s allFailures =
  Pr.callout "❓" $
    Pr.linesNonEmpty
      [ Pr.wrap ("I couldn't resolve any of" <> style ErrorSite "these" <> "names:"),
        "",
        annotatedsAsErrorSite s (Names.getAnnotation <$> allFailures),
        "",
        ambiguitiesToTable allFailures
      ]
  where
    -- Collapses identical failures which may have multiple annotations into a single failure.
    ambiguitiesToTable :: [Names.ResolutionFailure a] -> Pretty ColorText
    ambiguitiesToTable failures =
      let rows :: [(HQ.HashQualified Name, String, Maybe (NESet String))]
          rows = nubOrd . fmap toRow $ failures
          spacerRow = ("", "", "")
       in Pr.column3Header "Name" "Type" "Suggestions" $ spacerRow : (intercalateMap [spacerRow] prettyRow rows)

    toRow :: Names.ResolutionFailure annotation -> (HQ.HashQualified Name, String, Maybe (NESet String))
    toRow = \case
      Names.TermResolutionFailure name _ err ->
        ( name,
          "term",
          case err of
            Names.Ambiguous names refs localNames -> Just (ambiguous refs localNames (showTermRef (ppeFromNames names)))
            Names.NotFound -> Nothing
        )
      Names.TypeResolutionFailure name _ err ->
        ( name,
          "type",
          case err of
            Names.Ambiguous names refs localNames -> Just (ambiguous refs localNames (showTypeRef (ppeFromNames names)))
            Names.NotFound -> Nothing
        )
      Names.ConstructorResolutionFailure name _ err ->
        ( name,
          "constructor",
          case err of
            Names.Ambiguous names refs localNames ->
              Just
                ( ambiguous
                    refs
                    localNames
                    (\(ref, ty) -> showTermRef (ppeFromNames names) (Referent.Con ref ty))
                )
            Names.NotFound -> Nothing
        )
      where
        ambiguous :: Set ref -> Set Name -> (ref -> String) -> NESet String
        ambiguous refs localNames render =
          NES.unsafeFromSet (Set.map render refs <> Set.map (Text.unpack . Name.toText) localNames)

    ppeFromNames :: Names.Names -> PPE.PrettyPrintEnv
    ppeFromNames names =
      PPE.makePPE (PPE.hqNamer PPE.todoHashLength names) PPE.dontSuffixify

    prettyRow ::
      (HQ.HashQualified Name, String, Maybe (NESet String)) ->
      [(Pretty ColorText, Pretty ColorText, Pretty ColorText)]
    prettyRow (name, ty, mSet) = case mSet of
      Nothing -> [(prettyHashQualified0 name, Pr.string ty, Pr.hiBlack "No matches")]
      Just suggestions ->
        zipWith
          (\(x, y) z -> (x, y, z))
          ((prettyHashQualified0 name, Pr.string ty) : repeat ("", ""))
          (Pr.string <$> toList suggestions)

useExamples :: Pretty ColorText
useExamples =
  Pr.lines
    [ "Here's a few examples of valid `use` statements:",
      "",
      Pr.indentN 2 . Pr.column2 $
        [ (Pr.blue "use math sqrt", Pr.wrap "Introduces `sqrt` as a local alias for `math.sqrt`"),
          (Pr.blue "use List :+", Pr.wrap "Introduces `:+` as a local alias for `List.:+`."),
          (Pr.blue "use .foo bar.baz", Pr.wrap "Introduces `bar.baz` as a local alias for the absolute name `.foo.bar.baz`")
        ]
    ]

-- | Return the ordinal representation of a number in English.
--   A number ending with '1' must finish with 'st'
--   A number ending with '2' must finish with 'nd'
--   A number ending with '3' must finish with 'rd'
--   _except_ for 11, 12, and 13 which must finish with 'th'
ordinal :: (IsString s) => Int -> s
ordinal n = do
  let s = show n
  fromString $
    s ++ case drop (length s - 2) s of
      ['1', '1'] -> "th"
      ['1', '2'] -> "th"
      ['1', '3'] -> "th"
      _ -> case last s of
        '1' -> "st"
        '2' -> "nd"
        '3' -> "rd"
        _ -> "th"
