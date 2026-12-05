{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}

-- | The partial evaluator behind @specialize@
-- (unison-runtime/src/Unison/Runtime/ANF/Specialize/design.md, "How it works").
--
-- It walks the ANF of a lambda with some of its arguments known, and
-- produces a group of new code with them folded in. It handles only what
-- involves unknown values: everything computed from known values is run on
-- the interpreter, through 'SpecEnv', so nothing here knows what a
-- primitive means. The runtime supplies the environment
-- (Unison.Runtime.Machine.specializeClosure).
module Unison.Runtime.ANF.Specialize
  ( SpecEnv (..),
    SpecLimits (..),
    defaultSpecLimits,
    specializeLambda,
    ArgShape (..),
    specializeShaped,
  )
where

import Control.Exception (throwIO)
import Control.Exception qualified
import Control.Monad.Catch (MonadCatch)
import Control.Monad.Catch qualified
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Char (ord)
import Data.Graph qualified as Graph
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IM
import Data.List (find, mapAccumL)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import System.IO.Unsafe (unsafePerformIO)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Prelude
import Unison.Reference (Reference, Reference' (Builtin))
import Unison.Runtime.ANF
import Unison.Runtime.Builtin.Decls (exceptionRef, unitRef)
import Unison.Runtime.Foreign.Function.Type (ForeignFunc)
import Unison.Runtime.MCode (CombIx (..))
import Unison.Runtime.Stack
  ( Val,
    pattern BoxedVal,
    pattern BytesC,
    pattern CharVal,
    pattern DataC,
    pattern DoubleVal,
    pattern IntVal,
    pattern NatVal,
    pattern PAp,
    pattern TextC,
  )
import Unison.Runtime.Stack qualified as Stack
import Unison.Runtime.TypeTags (CTag (..))
import Unison.Symbol (Symbol)
import Unison.Type qualified as Ty
import Unison.Util.EnumContainers qualified as EC
import Unison.Util.Text qualified as Util.Text
import Unison.Var qualified as Var

-- | What the partial evaluator needs from the runtime. Each operation
-- that runs code answers Nothing when it can't do so safely now, which is
-- never an error: the code is then residualized.
data SpecEnv = SpecEnv
  { -- | the ANF of a loaded group, before optimization
    seGroup :: Reference -> Maybe (SuperGroup Reference Symbol),
    -- | a known function applied to known arguments, run on the interpreter
    seRun :: Val -> [Val] -> IO (Maybe Val),
    -- | a primitive or a foreign function applied to known arguments
    sePrim :: Either POp ForeignFunc -> [Val] -> IO (Maybe Val),
    -- | a data value from its constructor and fields
    seData :: Reference -> CTag -> [Val] -> IO (Maybe Val),
    -- | a closure of a group's lambda (by index) over the given arguments
    seClosure :: Reference -> Word64 -> [Val] -> IO (Maybe Val),
    -- | the reference of @specialize.boundary@, whose calls stay calls
    seBoundary :: Reference,
    -- | a term run on the interpreter, given values for its free variables
    -- (and how each is held): for code the partial evaluator doesn't look
    -- into but whose inputs are all known, a handler of any kind included
    seRunTerm :: [(Symbol, Mem)] -> Term -> [Val] -> IO (Maybe Val),
    -- | whether a builtin can call back into Unison code (apply or force a
    -- function it is given, resume a continuation), and so perform
    -- requests
    seCallsBack :: Reference -> Bool,
    -- | the codebase's name for a group, if the cache has one, to name the
    -- residual functions made from it
    seName :: Reference -> Maybe Text,
    -- | a note for whoever is watching (@UNISON_SPECIALIZE_DEBUG@): why a
    -- handler was kept
    seNote :: String -> IO ()
  }

-- | Bounds on the work: steps of the walk, residual functions, and the
-- depth of unfolding with no unknown match above it. Running out makes
-- the whole specialization give up, and the caller falls back to the
-- original code.
data SpecLimits = SpecLimits
  { slSteps :: !Int,
    slFunctions :: !Int,
    slDepth :: !Int,
    -- | how much code may be generated, in lets and matches ('emitted'):
    -- the caller sets it to a multiple of the size of the input, the
    -- function's code and the known values (Machine.specLimits)
    slOutput :: !Int,
    -- | whether handlers are fused; off for the second try, after the
    -- first ran out of 'slOutput' ('specializeLambda')
    slFuse :: !Bool,
    -- | whether the code after an unknown match under a fused handler is
    -- shared as a join point ('joined') or copied into each arm; off only
    -- to compare (@UNISON_SPECIALIZE_JOIN=off@)
    slJoin :: !Bool,
    -- | whether a call of an unknown function under a fused handler is
    -- made under a bridge ('bridgeCall') or keeps the handler; off only to
    -- compare (@UNISON_SPECIALIZE_BRIDGE=off@)
    slBridge :: !Bool
  }

defaultSpecLimits :: SpecLimits
defaultSpecLimits = SpecLimits {slSteps = 200000, slFunctions = 500, slDepth = 200, slOutput = 2000, slFuse = True, slJoin = True, slBridge = True}

type Term = ANormal Reference Symbol

-- | A function: a group and the index of one of its lambdas (0 for the
-- entry, @k * 2^16@ for the k-th local function).
data Fn = Fn !Reference !Word64
  deriving (Ord, Show)

-- | The number of a frame of the continuation ('KFrame'), from 'sNextId'.
-- Two frames with one number are one frame, pushed once and reached along
-- two paths.
newtype FrameId = FrameId Int
  deriving (Eq, Ord, Show)

-- | The number of a continuation captured while specializing, from
-- 'sNextId': what a key holds of it ('KKont').
newtype KontId = KontId Int
  deriving (Eq, Ord, Show)

-- | The number of a call being unfolded ('eStack'), from 'sNextUnfold'.
newtype UnfoldId = UnfoldId Int
  deriving (Eq, Ord, Show)

-- | What is known about a variable while specializing.
data Abs
  = -- | known entirely; the variable holding it in the output, if there is
    -- one already (an argument of the specialized closure)
    Known Val (Maybe Symbol)
  | -- | a known constructor with partially known fields, and whether
    -- every one is fully known ('fullyKnown'); made and matched as 'Con'
    Con_ Bool Reference CTag [Abs]
  | -- | a known function partially applied to partially known arguments,
    -- and whether every one is fully known; made and matched as 'Clo'
    Clo_ Bool Fn [Abs]
  | -- | unknown: a variable of the output, and how it is held
    Dyn Symbol Mem
  | -- | a request handled while specializing (a fused handler's argument):
    -- the ability, the operation, its arguments and its continuation
    SReq Reference CTag [Abs] Kont
  | -- | the value a fused handler's body finished with, given to the handler
    SPure Abs
  | -- | the continuation of a request handled while specializing
    SKont Kont
  | -- | the request a bridge's handler is given, unknown: its variable, and
    -- the bridge ('bridgeFn')
    SBridge Symbol Bridge

-- | The continuation of a request handled while specializing, with its
-- number, the frame of the handler that was given the request, and whether
-- it is resumed by calling a function made of it ('resume').
data Kont = Kont !KontId !FrameId !Bool KontBody

data KontBody
  = -- | the frames between the request and its handler, innermost first:
    -- resuming pushes them back ('resume')
    KFrames [KFrame]
  | -- | a real continuation, in a variable of the output: the one a
    -- bridge's handler is given with a request made by code not walked
    KReal Symbol Bridge

-- | What the body of a bridge knows of itself ('bridgeFn'): its function,
-- its continuation parameter, the handler as it takes it (its parameters
-- where its state is unknown), the abilities, and the frame an escape from
-- its body names.
data Bridge = Bridge
  { bFn :: Symbol,
    bKp :: Symbol,
    bTmpl :: Abs,
    bRefs :: [Reference],
    bId :: FrameId
  }

pattern Con :: Reference -> CTag -> [Abs] -> Abs
pattern Con r t fields <- Con_ _ r t fields
  where
    Con r t fields = Con_ (all fullyKnown fields) r t fields

pattern Clo :: Fn -> [Abs] -> Abs
pattern Clo f args <- Clo_ _ f args
  where
    Clo f args = Clo_ (all fullyKnown args) f args

{-# COMPLETE Known, Con, Clo, Dyn, SReq, SPure, SKont, SBridge #-}

-- | Whether nothing in the value is unknown, in constant time: a
-- constructor or a closure records it when it is made. A value that isn't
-- fully known can't be built as a value of the interpreter ('knownVal').
fullyKnown :: Abs -> Bool
fullyKnown = \case
  Known {} -> True
  Con_ known _ _ _ -> known
  Clo_ known _ _ -> known
  _ -> False

-- | The key of a residual function: the function, and what is known of
-- its arguments, with each unknown one a hole.
--
-- With how the function is called: 0 as it is; above 4, under fused
-- handlers whose states it is passed, giving the outermost @handle@'s
-- value, the number saying which of them it has a continuation parameter
-- for ('residualFnAs'); 3 and 4 a bridge. And with the abilities of those
-- handlers.
--
-- And with the abilities of the fused handlers out of reach (outside a
-- kept handler, or outside the ones it is passed): its body was walked
-- with a request to any of them escaping, so it makes none, and it can be
-- shared only where the same holds. A function made with no fused handler
-- around may request anything.
data Key = Key Int [[Reference]] [Reference] Fn [KArg]
  deriving (Eq, Ord)

-- | The abilities of some fused handlers, for a key.
fusedRefs :: [(FrameId, [Reference])] -> [Reference]
fusedRefs = S.toList . S.fromList . concatMap snd

-- | What is known of one argument, as part of a 'Key': an 'Abs' with its
-- variables forgotten, so that two calls knowing the same things have the
-- same key. Its 'Eq' and 'Ord' compare known values by address first (the
-- instances are at the end of the file).
data KArg
  = KKnown Val
  | KCon Reference CTag [KArg]
  | KClo Fn [KArg]
  | KHole Mem
  | -- | a continuation captured while specializing ('Kont'): code
    -- specialized on one resumes that one
    KKont KontId

-- | Whether two values are one boxed value, by address. False for some
-- that are (one not yet evaluated), never true for two that differ.
sameBoxed :: Val -> Val -> Bool
sameBoxed v w = case (v, w) of
  (BoxedVal !x, BoxedVal !y) -> isTrue# (reallyUnsafePtrEquality# x y)
  _ -> False

data GiveUp = GiveUp String
  deriving (Show)

-- | The call being unfolded with this number is the start of a loop: a call
-- inside it, of the same function with the same key, is about to become a
-- call of a residual function. The unfolding is abandoned and the call is
-- walked again as a call of that residual function, so that the loop's body
-- is generated once, not once inline and once as the function. Carries the
-- steps taken, which a rollback doesn't give back.
data Redo = Redo UnfoldId Int
  deriving (Show)

-- | The continuation with this number is resumed a second time. Walking
-- its frames again each time doubles the work at every request that
-- follows another, so the walk goes back to the request, and every
-- resumption is a call of one function made of the frames ('resume').
newtype Reify = Reify KontId
  deriving (Show)

-- | Something in the scope of the fused handler with this number could
-- perform its requests without the walk seeing them: the handler can't be
-- fused, and its @handle@ is walked again, kept.
data Escape = Escape FrameId String
  deriving (Show)

-- | One frame of the continuation: something waiting for a value.
data KFrame
  = -- | the rest of a let: the binder, how it is held, the scope, the body
    FLet !FrameId Mem Symbol E Term
  | -- | a call of the value on more arguments (a function applied to more
    -- arguments than it takes)
    FApp !FrameId E [Abs]
  | -- | a fused @handle@: the abilities, the handler, and the scope of the
    -- @handle@. A value reaching it is given to the handler's pure case; a
    -- request for one of the abilities is given to the handler, with the
    -- frames above this one as its continuation ('request')
    FDelim !FrameId [Reference] Abs E
  | -- | in the body of a residual function made under fused handlers, the
    -- part of the caller's continuation above one of them, unknown here: a
    -- parameter holding a closure ('contFn'). With the frame of the handler
    -- under it, and what the closure takes after the value: the state of
    -- each handler from that one out, as a handler with a variable for each
    -- unknown part, and the continuation parameter above each, if it has one
    FParam !FrameId !FrameId Symbol [(Maybe Symbol, Abs)]
  | -- | the code after an unknown match, while its arms are walked: an arm
    -- that reaches it leaves a call of the join point there ('joined')
    FJoin !FrameId

-- | Where a value goes: the frames waiting for it, innermost first, down
-- to the end of the code being made (a residual function's body, or the
-- body of a kept handler). The handlers handled while specializing are
-- frames of it, so a request finds its handler here, and what is between
-- the two is its continuation.
--
-- The end names the fused handlers out of reach beyond it, innermost
-- first: a request for one of them can't be handled from here, and
-- escapes. Each push keeps the fused handlers in reach from there and
-- the ones beyond the end, so that asking for them doesn't walk the stack.
data K
  = KEnd [(FrameId, [Reference])]
  | KPush [KFrame] [(FrameId, [Reference])] KFrame K

-- | The fused handlers in reach, innermost first.
inReach :: K -> [KFrame]
inReach = \case
  KEnd _ -> []
  KPush ds _ _ _ -> ds

-- | The fused handlers out of reach, beyond the end, innermost first.
beyondOf :: K -> [(FrameId, [Reference])]
beyondOf = \case
  KEnd bs -> bs
  KPush _ bs _ _ -> bs

-- | The innermost fused handler, in reach or not ('guardFused').
innermost :: K -> Maybe FrameId
innermost k = case inReach k of
  FDelim i _ _ _ : _ -> Just i
  _ -> fst <$> listToMaybe (beyondOf k)

push :: KFrame -> K -> K
push f k = KPush (if isDelim f then f : inReach k else inReach k) (beyondOf k) f k

frameId :: KFrame -> FrameId
frameId = \case
  FLet i _ _ _ _ -> i
  FApp i _ _ -> i
  FDelim i _ _ _ -> i
  FParam i _ _ _ -> i
  FJoin i -> i

isDelim :: KFrame -> Bool
isDelim = \case
  FDelim {} -> True
  _ -> False

-- | A join frame passes its value on, and is there only so that arms can
-- share what follows: a function that takes over what follows leaves it
-- out.
isJoin :: KFrame -> Bool
isJoin = \case
  FJoin {} -> True
  _ -> False

isEnd :: K -> Bool
isEnd = \case
  KEnd _ -> True
  _ -> False

-- | The frames down to the end, in time proportional to how many there
-- are.
frames :: K -> [KFrame]
frames = \case
  KEnd _ -> []
  KPush _ _ f k -> f : frames k

-- | Every fused handler, in reach or not, innermost first.
fusedAll :: K -> [(FrameId, [Reference])]
fusedAll k = [(i, rs) | FDelim i rs _ _ <- inReach k] ++ beyondOf k

-- | The end of code made apart from what follows it (the body of a kept
-- handler, the arms of a match bound to a variable): every fused handler
-- is out of reach.
stop :: K -> K
stop = KEnd . fusedAll

dropK :: Int -> K -> K
dropK n k
  | n <= 0 = k
  | otherwise = case k of
      KPush _ _ _ k' -> dropK (n - 1) k'
      end -> end

-- | How the value a continuation takes is held.
kMem :: K -> Mem
kMem = \case
  KPush _ _ (FLet _ m _ _ _) _ -> m
  _ -> BX

-- | What a handler's case is about to capture with its @shift@: the
-- continuation of a request handled while specializing, or, in a bridge,
-- the real one.
data Pending = PKont Kont | PBridge Bridge

-- | The state of one specialization, threaded through the whole walk
-- ('Walk'): the output so far (the residual functions and constants made, the
-- table that shares them by key, counters for fresh names), and the limits
-- and how much of them is used.
--
-- A walk that has to be abandoned ('Redo', 'Escape') puts back the state it
-- started with. What must survive that is in an 'IORef'.
--
-- What is known of each variable is not here: it is in 'E', which is
-- passed down and so follows scope. Neither are the handlers in force:
-- they are in 'K'.
data S = S
  { sFresh :: !Word64,
    -- | the next number for an indirect let, per lambda
    sLetNum :: !Word16,
    sSteps :: !Int,
    sMemo :: M.Map Key Symbol,
    -- | residual functions, finished
    sFns :: [(Symbol, SuperNormal Reference Symbol)],
    -- | constants beyond the closure's own arguments, newest first
    sConsts :: [(Symbol, Val)],
    -- | the keys of the residual functions being built, innermost first,
    -- for the whistle ('residualFn')
    sBuilding :: [(Fn, [KArg])],
    -- | the next number for a frame or a continuation
    sNextId :: !Int,
    -- | what a handler's case is about to capture with @shift@
    sPending :: Maybe (Pending, Reference),
    -- | the lets and matches generated so far ('emitted')
    sEmitted :: !Int,
    -- | per join point being made, the continuation at its match, and
    -- where arms reached the code after the match: the placeholder left
    -- there, the value, and the handlers in force ('joined')
    sJoins :: M.Map FrameId (K, [(Symbol, Abs, [Abs])]),
    -- | the residual functions that are join points
    sJoinFns :: S.Set Symbol,
    -- | the continuations resumed by walking their frames, and the
    -- functions made of the ones resumed by a call, by the continuation,
    -- the handlers it runs under and which of them have a continuation
    -- parameter ('resume')
    sResumed :: S.Set KontId,
    sKontFns :: M.Map (KontId, [KArg], [Bool], [Reference]) Symbol,
    -- | the unfoldings the walk is inside of, by number, and the next
    -- number ('Redo')
    sUnfolding :: S.Set UnfoldId,
    sNextUnfold :: !Int,
    -- | the calls found to start a loop ('Redo'): residual from the start
    -- when met again. Outside the state that a rollback restores, so that
    -- a loop inside another is found once, not once per attempt around it
    sLoops :: IORef (M.Map Fn [([KArg], [KArg])])
  }

-- | What the walk needs of its monad: what never changes during a
-- specialization, to read ('SpecCtx'); the state ('S'); @IO@, to run known
-- code; and exceptions caught with the state put back ('attempt').
type Walk m = (MonadReader SpecCtx m, MonadState S m, MonadIO m, MonadCatch m)

-- | What the runtime provides, and the limits on the work.
data SpecCtx = SpecCtx {cEnv :: SpecEnv, cLim :: SpecLimits}

askEnv :: (Walk m) => m SpecEnv
askEnv = asks cEnv

askLim :: (Walk m) => m SpecLimits
askLim = asks cLim

-- | A walk, or the exception it ended with. After an exception the state
-- is as it was when the walk began: what the walk did to it is undone.
attempt :: (Walk m, Exception x) => m a -> m (Either x a)
attempt = Control.Monad.Catch.try

data E = E
  { eVars :: M.Map Symbol Abs,
    -- | the variables of 'eVars' that aren't 'fullyKnown': a term with one
    -- of them free can't be run ('runIfKnown')
    eUnknown :: S.Set Symbol,
    -- | whether an unknown match has been residualized above, in the
    -- residual function being built
    eUnderDyn :: !Bool,
    eDepth :: !Int,
    -- | the calls being unfolded around this code, innermost first, each
    -- with the key of its arguments: what the whistle looks at before
    -- unfolding another under an unknown match ('call'), and for 'Redo'
    -- the fused handlers it was under and its number
    eStack :: [(Fn, [KArg], [KArg], UnfoldId)]
  }

-- | The specialization of the lambda at an index of a group, on its first
-- arguments: a group whose entry takes those arguments, then the extra
-- constants returned, then the remaining parameters; or Nothing when there
-- is no code for the lambda or the work runs out.
specializeLambda ::
  SpecEnv ->
  SpecLimits ->
  Reference ->
  Word64 ->
  [Val] ->
  IO (Either String (SuperGroup Reference Symbol, [Val]))
specializeLambda env lim r i args =
  specializeLambda1 env lim r i args >>= \case
    -- fused handlers copy code, and the ones that grew it may be finished
    -- by the time the budget runs out: once more, with every handler kept
    Left why
      | why == tooBig,
        slFuse lim -> do
          seNote env "too much code with handlers fused: once more with every handler kept"
          specializeLambda1 env lim {slFuse = False} r i args
    made -> pure made

tooBig :: String
tooBig = "the size of the generated code"

-- | What is known of an argument without its value: nothing; that it is
-- a closure of a function, with what is known of each value it captured;
-- or that it is a constructor, with what is known of its fields. The
-- parts of which nothing is known are its /leaves/.
data ArgShape
  = AnyArg
  | FnArg Reference Word64 [ArgShape]
  | DataArg Reference CTag [ArgShape]
  deriving (Eq, Ord, Show)

-- | 'specializeLambda' on the shapes of the lambda's first arguments, not
-- their values: the group's entry takes the leaves of those arguments, in
-- order, then the extra constants, then the remaining parameters. One
-- group so serves every closure of the shape, whatever numbers it holds
-- (a function given to a loop: Unison.Runtime.Machine.loopFunction).
specializeShaped ::
  SpecEnv ->
  SpecLimits ->
  Reference ->
  Word64 ->
  [ArgShape] ->
  IO (Either String (SuperGroup Reference Symbol, [Val]))
specializeShaped env lim r i shapes = specializeArgs env lim r i (Right shapes)

specializeLambda1 ::
  SpecEnv ->
  SpecLimits ->
  Reference ->
  Word64 ->
  [Val] ->
  IO (Either String (SuperGroup Reference Symbol, [Val]))
specializeLambda1 env lim r i args = specializeArgs env lim r i (Left args)

specializeArgs ::
  SpecEnv ->
  SpecLimits ->
  Reference ->
  Word64 ->
  Either [Val] [ArgShape] ->
  IO (Either String (SuperGroup Reference Symbol, [Val]))
specializeArgs env lim r i args0 = case lambdaOf env (Fn r i) of
  Nothing -> pure (Left "no code for the lambda")
  Just (Lambda ccs (ABTN.TAbss vs body), locals)
    | length vs < nargs -> pure (Left "more arguments than parameters")
    | otherwise ->
        either (\(GiveUp why) -> Left why) id <$> Control.Exception.try @GiveUp do
          fmap (either (\(Reify _) -> Left "a continuation resumed twice, with no request to go back to") id) . Control.Exception.try @Reify $
            either (\(Escape _ why) -> Left ("an escape from a fused handler: " ++ why)) id
              <$> Control.Exception.try @Escape
                ( Right <$> do
                    newIORef M.empty >>= \loopsRef ->
                      flip evalStateT (S {sFresh = 0, sLetNum = 1, sSteps = 0, sMemo = M.empty, sFns = [], sConsts = [], sBuilding = [], sNextId = 0, sPending = Nothing, sEmitted = 0, sJoins = M.empty, sJoinFns = S.empty, sResumed = S.empty, sKontFns = M.empty, sUnfolding = S.empty, sNextUnfold = 1, sLoops = loopsRef}) . flip runReaderT (SpecCtx env lim) $ do
                        -- what is known of each argument, and the entry's
                        -- parameters for them: a known value's own, or
                        -- one for each leaf of a shape
                        (argAbs, argParams) <- case args0 of
                          Left known -> do
                            syms <- traverse freshNamed (take nargs vs)
                            pure (zipWith (\v s -> Known v (Just s)) known syms, map (,BX) syms)
                          Right shapes -> do
                            rs <- sequence (zipWith3 shaped (take nargs vs) (take nargs ccs) shapes)
                            pure (map fst rs, concatMap snd rs)
                        let argSyms = map fst argParams
                        restSyms <- traverse freshNamed (drop nargs vs)
                        let restMems = drop nargs ccs
                            binds =
                              zip vs argAbs
                                ++ zip (drop nargs vs) (zipWith Dyn restSyms restMems)
                            -- the entry is the first call being unfolded
                            -- (its number is 0)
                            e0 = newEnv (localBinds r locals ++ binds) False 0 [(Fn r i, map (keyOf . snd) binds, [], UnfoldId 0)]
                        body0 <-
                          unfolding (UnfoldId 0) (partialEval e0 body (KEnd [])) $
                            residualCall (Fn r i) (map snd binds) (KEnd [])
                        consts <- gets (reverse . sConsts)
                        fns0 <- gets sFns
                        let constSyms = argSyms ++ map fst consts
                            -- a join point uses variables of where it is called: they
                            -- become parameters, before inlining: 'freeNeeds' takes
                            -- every name to be bound once, and two copies of a function
                            -- bind the same names
                            free = freeNeeds (S.fromList constSyms) fns0
                            mems =
                              M.fromList $
                                argParams
                                  ++ zip restSyms restMems
                                  ++ binderMems body0
                                  ++ concat [zip ps ms ++ binderMems bd | (_, Lambda ms (ABTN.TAbss ps bd)) <- fns0]
                            memOfVar x = M.findWithDefault BX x mems
                            fns1 =
                              [ (f, Lambda (map memOfVar xs ++ ms) (ABTN.TAbss (xs ++ ps) (threadConsts free bd)))
                              | (f, Lambda ms (ABTN.TAbss ps bd)) <- fns0,
                                let xs = M.findWithDefault [] f free
                              ]
                        joins <- gets sJoinFns
                        let (fns, body') = inlineFns joins fns1 (threadConsts free body0)
                        let needs = constNeeds constSyms fns
                            thread = renumberLets . threadConsts needs
                            entry =
                              Lambda
                                (map snd argParams ++ map (const BX) consts ++ restMems)
                                (ABTN.TAbss (constSyms ++ restSyms) (thread body'))
                            fns' =
                              [ (f, Lambda (map (const BX) cs ++ ms) (ABTN.TAbss (cs ++ ps) (thread bd)))
                              | (f, Lambda ms (ABTN.TAbss ps bd)) <- fns,
                                let cs = M.findWithDefault [] f needs
                              ]
                        pure (Rec fns' entry, map snd consts)
                )
  where
    nargs = either length length args0
    shaped v m = \case
      AnyArg -> freshNamed v <&> \s -> (Dyn s m, [(s, m)])
      FnArg r' i' ss -> traverse (shaped v BX) ss <&> \rs -> (Clo (Fn r' i') (map fst rs), concatMap snd rs)
      DataArg r' t ss -> traverse (shaped v BX) ss <&> \rs -> (Con r' t (map fst rs), concatMap snd rs)

-- | A lambda of a group, with the group's local functions by variable.
lambdaOf :: SpecEnv -> Fn -> Maybe (SuperNormal Reference Symbol, [(Symbol, Word64)])
lambdaOf env (Fn r i) = do
  Rec grp ent <- seGroup env r
  let locals = zip (map fst grp) [fromIntegral k `shiftL'` 16 | k <- [1 :: Int ..]]
      k = i `div` 65536
  lam <-
    if i == 0
      then Just ent
      else
        if i `mod` 65536 == 0 && k >= 1 && fromIntegral k <= length grp
          then Just (snd (grp !! (fromIntegral k - 1)))
          else Nothing
  pure (lam, locals)
  where
    shiftL' x n = x * (2 ^ (n :: Int))

-- | The group's local functions, as known functions of nothing yet.
localBinds :: Reference -> [(Symbol, Word64)] -> [(Symbol, Abs)]
localBinds r locals = [(v, Clo (Fn r ix) []) | (v, ix) <- locals]

lamArity :: SuperNormal Reference Symbol -> Int
lamArity (Lambda ccs _) = length ccs

-- | A new variable with the name given, made unique: the name of the
-- program's variable it stands for, so that 'runtime.ir' shows the
-- program's names, or a synthetic one ('syn') for what the program has no
-- variable for. The ids start above any the program's
-- own variables have, so a new variable never equals one of them (code
-- kept as it is keeps its binders).
freshNamed :: (Walk m) => Symbol -> m Symbol
freshNamed v = do
  n <- gets sFresh
  modify' \s -> s {sFresh = n + 1}
  pure (Var.freshenId (n + 2 ^ (40 :: Int)) v)

syn :: Text -> Symbol
syn = Var.named

letNum :: (Walk m) => m Word16
letNum = do
  n <- gets sLetNum
  modify' \s -> s {sLetNum = n + 1}
  pure n

-- | Counts a step of the walk. Out of steps under a fused handler, that
-- handler is given up on, as when the code grows too big ('emitted'): a
-- continuation resumed more than once is walked each time, which can take
-- long. With none in force, the specialization is given up on.
tick :: (Walk m) => K -> m ()
tick k = do
  lim <- askLim
  n <- gets sSteps
  when (n >= slSteps lim) (guardFused k "the steps of the walk" >> giveUp "steps")
  modify' \s -> s {sSteps = n + 1}

look :: E -> Symbol -> Abs
look e v = fromMaybe (Dyn v BX) (M.lookup v (eVars e))

bind :: Symbol -> Abs -> E -> E
bind v a e =
  e
    { eVars = M.insert v a (eVars e),
      eUnknown = (if fullyKnown a then S.delete else S.insert) v (eUnknown e)
    }

-- | The environment of a function's body: its variables, whether an
-- unknown match is above, the depth, and the calls being unfolded.
newEnv :: [(Symbol, Abs)] -> Bool -> Int -> [(Fn, [KArg], [KArg], UnfoldId)] -> E
newEnv binds = E vars (M.keysSet (M.filter (not . fullyKnown) vars))
  where
    vars = M.fromList binds

newId :: (Walk m) => m FrameId
newId = do
  n <- gets sNextId
  modify' \s -> s {sNextId = n + 1}
  pure (FrameId n)

-- | A value given to the continuation: to its innermost frame, with the
-- rest of the frames as the continuation from there.
ret :: (Walk m) => K -> Abs -> m Term
ret k a = case k of
  KEnd _ -> toVar k a (pure . TVar)
  KPush _ _ f below -> case f of
    FLet _ _ v e bo -> partialEval (bind v a e) bo below
    FApp _ e as -> call e a as below
    -- the end of a fused handler's body: its pure case
    FDelim _ _ h e -> callHandler e h (SPure a) below
    FParam _ did kp takes -> contCall did kp takes a below
    FJoin jid -> joinAt jid a below

-- | Gives an unknown result: a residual computation of it, then the rest.
dynResult :: (Walk m) => K -> Mem -> Term -> m Term
dynResult k _ code = case k of
  KEnd _ -> pure code
  KPush _ _ (FLet _ m h _ _) _ -> bound m h
  _ -> bound BX (syn "r")
  where
    bound m h = do
      emitted k
      x <- freshNamed h
      n <- letNum
      rest <- ret k (Dyn x m)
      pure (TLets (Indirect n) [x] [m] code rest)

-- | Like 'dynResult' for a primitive, bound by a direct let.
dynPrim :: (Walk m) => K -> Term -> m Term
dynPrim k code = case k of
  KEnd _ -> pure code
  KPush _ _ (FLet _ m h _ _) _ -> bound m h
  _ -> bound BX (syn "r")
  where
    bound m h = do
      emitted k
      x <- freshNamed h
      rest <- ret k (Dyn x m)
      pure (TLets Direct [x] [m] code rest)

-- | A value reaching a continuation parameter ('FParam'): a call of it with
-- the value, the states of the handlers under it and their continuation
-- parameters. The handlers in force there must be the ones the parameter
-- was made for, or ones that cases installed in their place, of the same
-- shapes. The call gives the outermost of those handles' value, and the
-- walk goes on after that handle.
contCall :: (Walk m) => FrameId -> Symbol -> [(Maybe Symbol, Abs)] -> Abs -> K -> m Term
contCall did kp takes v below = do
  env <- askEnv
  let n = length takes
      raw = take n (segments (frames below))
      segs = [(filter (not . isJoin) seg, d) | (seg, d) <- raw]
      rest = dropK (sum [length seg + 1 | (seg, _) <- raw]) below
      tmpls = map snd takes
      conts = map (isJust . fst) takes
      aligned = zipWithM (\t (_, d) -> case d of FDelim _ _ h _ -> alignTo t (opened env h); _ -> Nothing) tmpls segs
  case (segs, aligned) of
    (([], _) : _, Just lss) | length segs == n -> do
      -- what a case left waiting between two of the handlers is the
      -- continuation above the outer one
      ks <- contsFor (fusedAll rest) segs tmpls conts
      toVar below v \x -> toVars below (concat lss) \ls -> closures below ks \kxs ->
        dynResult rest BX (TApp (FVar kp) (x : ls ++ kxs))
    _ -> escapeTo did "a loop's continuation reached under handlers of other shapes than it was passed"

-- | The continuation above each of some fused handlers, for the ones that
-- are to have one (the flags): a continuation parameter passed on, when it
-- is all that is above the handler and takes what is wanted, or a function
-- made of the frames there ('contFn'). Given each handler with the frames
-- above it, and the handlers as the continuations are to take them.
contsFor :: (Walk m) => [(FrameId, [Reference])] -> [([KFrame], KFrame)] -> [Abs] -> [Bool] -> m [Maybe (Either Symbol Symbol)]
contsFor beyond segs tmpls conts =
  for (zip3 [0 ..] segs conts) \(i, (seg, _), c) ->
    if not c
      then pure Nothing
      else case seg of
        [FParam _ _ kp takes]
          | length takes == length segs - i,
            map (isJust . fst) (drop 1 takes) == drop (i + 1) conts,
            and (zipWith (\(_, t) t' -> safeEq (keyOf t) (keyOf t')) takes (drop i tmpls)) ->
              pure (Just (Left kp))
        _ -> Just . Right <$> contFn (const (pure ())) beyond seg (drop i ds) (drop i tmpls) (False : drop (i + 1) conts)
  where
    ds = map snd segs

-- | A value reaching the code after an unknown match whose arms are being
-- walked ('joined'): a placeholder for a call of the join point, if the
-- continuation from here stands for the one at the match ('standFor').
-- Otherwise, or once the join point is made (this frame can be part of a
-- captured continuation, resumed later), the code after the match, once
-- more.
joinAt :: (Walk m) => FrameId -> Abs -> K -> m Term
joinAt jid a below =
  gets (M.lookup jid . sJoins) >>= \case
    Just (k0, recs)
      | material a,
        Just hs <- standFor k0 below,
        all material hs -> do
          ph <- freshNamed (syn "join")
          modify' \st -> st {sJoins = M.insert jid (k0, (ph, a, hs) : recs) (sJoins st)}
          pure (TVar ph)
    _ -> ret below a

-- | Whether the second continuation stands for the first, and if so its
-- handlers, one per fused handler. It does if it has the same frames, but
-- that a fused handler may be another of the same function for the same
-- abilities: the one a case installed around a resumption.
standFor :: K -> K -> Maybe [Abs]
standFor a b = case (a, b) of
  (KEnd _, KEnd _) -> Just []
  (KPush _ _ (FDelim i rs h _) a', KPush _ _ (FDelim j rs' h' _) b')
    | i == j || (rs == rs' && sameFn h h') -> (h' :) <$> standFor a' b'
  (KPush _ _ f a', KPush _ _ g b')
    | not (isDelim f), not (isDelim g), frameId f == frameId g -> standFor a' b'
  _ -> Nothing
  where
    sameFn x y = case (x, y) of
      (Clo f as, Clo g bs) -> f == g && length as == length bs
      _ -> sameAbs x y

-- | A continuation with its fused handlers replaced, in order.
setHandlers :: K -> [Abs] -> K
setHandlers k hs = case (k, hs) of
  (KPush _ _ (FDelim i rs _ e) k', h : hs') -> push (FDelim i rs h e) (setHandlers k' hs')
  (KPush _ _ f k', _) -> push f (setHandlers k' hs)
  (end, _) -> end

-- | The walk: the output code for a term, given what is known of its
-- variables. A term whose value is known emits nothing and passes the
-- value on; anything else emits code for what is unknown, specialized on
-- what is known.
--
-- * @env@: how to run known code and look up loaded functions.
-- * @lim@: the limits on steps, depth and output.
-- * @e@: what is known of each variable in scope ('Abs'), and the calls
--   being unfolded around this term.
-- * @t@: the term, in the original code.
-- * @k@: where the term's value goes ('K'): the tail of the function
--   being made, the rest of a let, or the end of a handler's body.
--
-- The result is the output for @t@ together with everything after it,
-- since @k@ walks the rest once it has the value.
partialEval :: (Walk m) => E -> Term -> K -> m Term
partialEval e t k =
  tick k >> askEnv >>= \env -> case t of
    TVar v -> ret k (look e v)
    TLit l -> literal l
    TBLit l -> literal l
    TLets _ [v] [m] bn bo -> do
      fid <- newId
      partialEval e bn (push (FLet fid m v e bo) k)
    TLets {} -> opaque e t k
    TName v f as bo -> do
      let fa = case f of
            Left r -> Clo (Fn r 0) []
            Right lv -> look e lv
      a <- partial fa (map (look e) as)
      case a of
        Just a' -> partialEval (bind v a' e) bo k
        Nothing -> opaque e t k
    TMatch v br -> match e v br k
    TCon r tg as -> ret k (Con r tg (map (look e) as))
    TApp (FComb r) as
      | r == seBoundary env -> boundary e (map (look e) as) k
      | otherwise -> call e (Clo (Fn r 0) []) (map (look e) as) k
    TApp (FVar f) as -> call e (look e f) (map (look e) as) k
    TApp (FPrim p) as -> prim e p (map (look e) as) k
    TApp (FReq r t) as -> request e r t (map (look e) as) k
    THnd rs h Nothing body -> handler e t rs h body k
    TShift r v body ->
      gets sPending >>= \case
        -- the case of a fused handler capturing its request's continuation
        Just (p, r') | r' == r -> do
          modify' \st -> st {sPending = Nothing}
          case p of
            PKont kont -> partialEval (bind v (SKont kont) e) body k
            -- a bridge's case: the shift is real, and the continuation it
            -- binds is the rest of the code the bridge is around
            PBridge b -> do
              v' <- freshNamed v
              FrameId n <- newId
              TShift r v' <$> partialEval (bind v (SKont (Kont (KontId n) (bId b) False (KReal v' b))) e) body k
        _ -> do
          v' <- freshNamed v
          body' <- partialEval (bind v (Dyn v' BX) e) body (stop k)
          dynResult k BX (TShift r v' body')
    TFrc v -> case look e v of
      Dyn {} -> opaque e t k
      a -> call e a [] k
    _ -> opaque e t k
  where
    literal l = case litVal l of
      Just v -> ret k (Known v Nothing)
      Nothing -> opaque e t k

-- | A literal's value, for the literals that are values of their own.
litVal :: Lit Reference -> Maybe Val
litVal = \case
  N n -> Just (NatVal n)
  I i -> Just (Stack.IntVal (fromIntegral i))
  F d -> Just (Stack.DoubleVal d)
  C c -> Just (Stack.CharVal c)
  T t -> Just (Stack.boxedVal (TextC t))
  LM _ -> Nothing
  LY _ -> Nothing

-- | A known function applied to more arguments, without calling it.
partial :: (Walk m) => Abs -> [Abs] -> m (Maybe Abs)
partial a as =
  askEnv >>= \env -> case a of
    Clo fn caps -> pure (Just (Clo fn (caps ++ as)))
    Known v _ | Just (fn, caps) <- knownClosure env v -> pure (Just (Clo fn (caps ++ as)))
    _ -> pure Nothing

-- | A known closure as a function and its arguments, when there is code
-- for the function or it is an entry (a builtin's, say), which a call can
-- name directly.
knownClosure :: SpecEnv -> Val -> Maybe (Fn, [Abs])
knownClosure env = \case
  BoxedVal (PAp (CIx r _ i) _ seg)
    | i == 0 || isJust (lambdaOf env (Fn r i)) ->
        Just (Fn r i, [Known v Nothing | v <- Stack.segToList seg])
  _ -> Nothing

-- | A call. Known all the way: run it. A known function: unfold it, or,
-- under an unknown match, call a residual function specialized on what is
-- known of the arguments. Anything else stays a call.
call :: (Walk m) => E -> Abs -> [Abs] -> K -> m Term
call e fa as k =
  askEnv >>= \env ->
    askLim >>= \lim -> case fa of
      -- resuming the continuation of a request handled while specializing
      Clo (Fn r 0) [SKont kont] | r == jumpCont, [v] <- as -> resume kont v k
      Clo fn caps -> callFn fn (caps ++ as)
      Known v _ | Just (fn, caps) <- knownClosure env v -> callFn fn (caps ++ as)
      _ -> runOr (fa : as) do
        case inReach k of
          -- under one fused handler: the call under a bridge, which hands its
          -- requests to the handler
          [_] | slBridge lim -> toVarApp k fa as \g xs -> bridgeCall (TApp (FVar g) xs) k
          _ -> guardFused k ("a call of an unknown function" ++ (case fa of Dyn x _ -> ", " ++ show (Var.name x); _ -> "")) >> toVarApp k fa as \g xs -> dynResult k BX (TApp (FVar g) xs)
  where
    -- the call run on the interpreter if everything is known, otherwise the
    -- fallback
    runOr parts fallback =
      allKnown parts >>= \case
        Just (f : xs) ->
          askEnv >>= \env ->
            liftIO (seRun env f xs) >>= \case
              Just r -> ret k (Known r Nothing)
              Nothing -> fallback
        _ -> fallback
    kind = \case
      SReq {} -> "a request"
      SPure {} -> "a pure case's value"
      SKont {} -> "a known continuation"
      SBridge {} -> "a request"
      Known {} -> "a known value"
      Con {} -> "a constructor"
      Clo {} -> "a closure"
      Dyn {} -> "an unknown value"
    -- An element of a known list at an unknown index (@List.at@), when
    -- the list is short and holds code or data: a match on the index, each
    -- arm knowing its element, so that what follows is specialized on it.
    -- A handler that finds its case in a list by the operation's number
    -- has each case specialized this way.
    atKnown fn@(Fn r _) args orElse =
      askEnv >>= \env -> case args of
        [Dyn x m, lst]
          | r == Builtin "List.at" ->
              allKnown [Clo fn [], lst] >>= \case
                Just [fv, lv] -> do
                  let elemsFrom j acc
                        | j > (8 :: Word64) = pure Nothing
                        | otherwise =
                            liftIO (seRun env fv [NatVal j, lv]) >>= \case
                              Just v
                                | Just (_, []) <- knownData v -> pure (Just (reverse acc, v))
                                | otherwise -> elemsFrom (j + 1) (v : acc)
                              Nothing -> pure Nothing
                      structured v = case knownData v of
                        Just (_, fs) -> any (\f -> isJust (knownData f) || isJust (knownClosure env f)) fs
                        Nothing -> False
                  elemsFrom 0 [] >>= \case
                    Just (elems, none) | any structured elems -> do
                      ys <- traverse (const (freshNamed (syn "at"))) elems
                      yn <- freshNamed (syn "at")
                      ix <- freshNamed (syn "i")
                      let arms = EC.mapFromList (zip [0 ..] (map TVar ys))
                          br
                            | m == UN = MatchIntegral arms (Just (TVar yn))
                            | otherwise = MatchNumeric Ty.natRef arms (Just (TVar yn))
                          binds = (ix, Dyn x m) : (yn, Known none Nothing) : zip ys [Known v Nothing | v <- elems]
                      match (foldr (uncurry bind) e binds) ix br k
                    _ -> orElse
                _ -> orElse
        _ -> orElse
    callFn fn@(Fn r i) args =
      askEnv >>= \env ->
        askLim >>= \lim -> case lambdaOf env fn of
          -- a builtin, or code not loaded here: a call, unless it can run
          Nothing
            | i == 0 ->
                runOr (Clo fn [] : args) . atKnown fn args $ do
                  when (seCallsBack env r) (guardFused k ("a builtin that calls back into Unison code, " ++ show r ++ " on " ++ unwords (map kind args)))
                  toVars k args \xs -> dynResult k BX (TApp (FComb r) xs)
            | otherwise -> liftIO . throwIO $ GiveUp "a local function with no code"
          Just (lam@(Lambda _ (ABTN.TAbss vs body)), locals)
            | length args < lamArity lam -> ret k (Clo fn args)
            | length args > lamArity lam -> do
                fid <- newId
                call e (Clo fn []) (take (lamArity lam) args) (push (FApp fid e (drop (lamArity lam) args)) k)
            | otherwise -> runOr (Clo fn [] : args) $ do
                -- With no unknown match above, the call is unfolded: whether
                -- that ends is up to what is known, as it is when the program
                -- runs. Under one it is unfolded too, so that what it gives is
                -- known to what follows (a closure it builds, a constructor),
                -- unless that could go on forever: the same function is being
                -- unfolded or built around this call with arguments no bigger
                -- (the whistle, 'embeds'), or it has a residual function for
                -- these arguments already. Then it is a call of a residual
                -- function, whose result is unknown. An interpreter going into
                -- a part of its program unfolds; coming back round to the same
                -- code, it makes the residual function that is the loop.
                building <- gets sBuilding
                memo <- gets sMemo
                let k0 = map keyOf args
                    behindRefs = fusedRefs (fusedAll k)
                    -- a function made under fused handlers has them after its
                    -- arguments in its key. An argument unknown now that was known then counts too:
                    -- this call is the general one, the loop
                    grown (fn', ks) = fn' == fn && length ks >= length k0 && and (zipWith noSmaller ks k0)
                    noSmaller a b = case b of
                      KHole _ -> True
                      _ -> embeds a b
                    again =
                      any grown [(f, ks) | (f, ks, _, _) <- eStack e]
                        || any grown building
                        || M.member (Key 0 [] behindRefs fn k0) memo
                    e' hk uid = newEnv (localBinds r locals ++ zip vs args) (eUnderDyn e) (eDepth e + 1) ((fn, k0, hk, uid) : eStack e)
                    -- the same call again: the same key, under fused handlers
                    -- in the same states (a loop whose first round has a
                    -- handler's state known and the rest don't is not the
                    -- same call, and its first round stays unfolded)
                    sameKey hk ks hs = same ks k0 && same hs hk
                    same xs ys = length xs == length ys && and (zipWith safeEq xs ys)
                let hk = [keyOf h | FDelim _ _ h _ <- inReach k]
                loops <- gets sLoops >>= liftIO . readIORef
                active <- gets sUnfolding
                if eDepth e < slDepth lim && not (eUnderDyn e && again) && not (any (\(ks, hs) -> sameKey hk ks hs) (M.findWithDefault [] fn loops))
                  then do
                    uid <- UnfoldId <$> gets sNextUnfold
                    modify' \s -> s {sNextUnfold = sNextUnfold s + 1}
                    unfolding uid (partialEval (e' hk uid) body k) (residualCall fn args k)
                  else case [uid | (f, ks, hs, uid) <- eStack e, f == fn, sameKey hk ks hs, S.member uid active] of
                    -- this call closes a loop that an unfolding around it
                    -- started: that one becomes the call of the loop
                    uid : _ -> do
                      ref <- gets sLoops
                      liftIO (modifyIORef' ref (M.insertWith (++) fn [(k0, hk)]))
                      steps <- gets sSteps
                      liftIO (seNote env ("a loop starts at an unfolding of " ++ maybe (show fn) show (case fn of Fn r' 0 -> seName env r'; _ -> Nothing) ++ ": walked again as a call"))
                      liftIO (throwIO (Redo uid steps))
                    [] -> residualCall fn args k

-- | An unfolding with this number, or what to do in its place if a call
-- inside it turns out to close a loop it started ('Redo'): the state goes
-- back to where the unfolding began, but for the steps taken.
unfolding :: (Walk m) => UnfoldId -> m Term -> m Term -> m Term
unfolding uid walk instead = do
  modify' \s -> s {sUnfolding = S.insert uid (sUnfolding s)}
  s0 <- get
  attempt walk >>= \case
    Right t -> t <$ modify' \s1 -> s1 {sUnfolding = S.delete uid (sUnfolding s1)}
    Left (Redo i steps)
      | i == uid -> put s0 {sSteps = steps, sUnfolding = S.delete uid (sUnfolding s0)} >> instead
      | otherwise -> liftIO (throwIO (Redo i steps))

-- | A residual function for a call with no fused handler in reach
-- ('residualFnAs'): its variable and, per argument, the values its call
-- passes for the unknown parts (the caller puts them in variables).
residualFn :: (Walk m) => K -> Fn -> [Abs] -> m (Symbol, [[Abs]])
residualFn k fn args = (\(f, _, leaves) -> (f, leaves)) <$> residualFnAs [] (fusedAll k) [] fn args

-- | A call that becomes a call of a residual function.
--
-- With fused handlers in reach, the function is the call and everything
-- after it down to the end of the outermost of them: it is passed the
-- handlers' states, and gives that @handle@'s value, with which the walk
-- goes on after the @handle@. A case that doesn't resume returns its
-- value from the function; one that resumes goes on in it.
--
-- What is waiting above a handler (the rest of the body after the call,
-- or what follows an inner @handle@) is the caller's, so the function
-- takes it as a closure ('contFn') and calls it with its value and the
-- states. With nothing waiting, as for a call in the last position of a
-- handler's body, there is no closure: a loop written with a tail call is
-- a loop.
residualCall :: (Walk m) => Fn -> [Abs] -> K -> m Term
residualCall fn args k = case segs of
  [] -> do
    (rf, leaves) <- residualFn k fn args
    toVars k (concat leaves) \xs -> dynResult k BX (TApp (FVar rf) xs)
  _ -> do
    env <- askEnv
    -- A handler none of whose cases resumes (an abort) gains nothing from
    -- being fused around a call that isn't in its last position: the call
    -- would be passed what follows it as a closure, so that a case could
    -- skip it. Kept, the handler is real, the call an ordinary one, and a
    -- request unwinds to the handler.
    case [d | ((_ : _, d@(FDelim _ _ h _)), True) <- zip segs conts, neverResumes env h] of
      FDelim fid _ _ _ : _ -> escapeTo fid "a handler that never resumes, around a call with more to do after it"
      _ -> pure ()
    (rf, tmpls, leaves) <- residualFnAs conts beyond ds fn args
    ks <- contsFor beyond segs tmpls conts
    toVars k (concat leaves) \xs -> closures k ks \kxs ->
      dynResult kout BX (TApp (FVar rf) (xs ++ kxs))
  where
    fs = frames k
    -- down to the outermost fused handler in reach
    kd = reverse (dropWhile (not . isDelim) (reverse fs))
    kout = dropK (length kd) k
    beyond = fusedAll kout
    segs = segments (filter (not . isJoin) kd)
    ds = map snd segs
    -- a handler outside one that has a continuation has one too: a case
    -- of the inner one can leave work waiting between them, which that
    -- continuation is given ('contCall')
    conts = scanl1 (||) (map (not . null . fst) segs)

-- | Whether no case of a handler uses its request's continuation: the
-- handler's function is a match on the request, perhaps after some lets,
-- and each case's @shift@ binds a variable its body doesn't use. False
-- when that can't be seen.
neverResumes :: SpecEnv -> Abs -> Bool
neverResumes env h = case opened env h of
  Clo fn _ | Just (Lambda _ (ABTN.TAbss vs body), _) <- lambdaOf env fn, not (null vs) -> go (last vs) body
  _ -> False
  where
    go req = \case
      TLets _ _ _ _ bo -> go req bo
      TName _ _ _ bo -> go req bo
      TMatch v (MatchRequest arms _) | v == req -> and [arm b | (_, cs) <- arms, (_, (_, ABTN.TAbss _ b)) <- EC.mapToList cs]
      _ -> False
    arm = \case
      TShift _ kv b -> unused kv b
      _ -> False
    -- the continuation is first made a function (a closure of
    -- @jumpCont@), which is what a case would call
    unused kv = \case
      TName x _ as bo | kv `elem` as -> S.notMember x (ABTN.freeVars bo) && unused kv bo
      b -> S.notMember kv (ABTN.freeVars b)

-- | Frames ending in a fused handler, as each handler with the frames
-- above it.
segments :: [KFrame] -> [([KFrame], KFrame)]
segments fs = case break isDelim fs of
  (seg, d : rest) -> (seg, d) : segments rest
  _ -> []

-- | A variable for each continuation: a parameter passed on, or a closure
-- of the function made for it.
closures :: (Walk m) => K -> [Maybe (Either Symbol Symbol)] -> ([Symbol] -> m Term) -> m Term
closures k ks f = go ks []
  where
    go [] acc = f (reverse acc)
    go (Nothing : more) acc = go more acc
    go (Just (Left kp) : more) acc = go more (kp : acc)
    go (Just (Right c) : more) acc = do
      kx <- freshNamed (syn "k")
      emitted k
      TName kx (Right c) [] <$> go more (kx : acc)

-- | The continuation under fused handlers passed as states: a handler
-- frame for each, with its handler as given, and above each one that has
-- a continuation parameter, that parameter ('FParam'). Gives the
-- continuation, the parameters, and each new handler frame's number with
-- the number of the frame it stands for.
underDelims :: (Walk m) => [(FrameId, [Reference])] -> [Bool] -> [KFrame] -> [Abs] -> m (K, [Symbol], [(FrameId, FrameId)])
underDelims beyond conts ds hs = do
  rows <- for (zip3 conts ds hs) \(c, d, h) -> do
    i <- newId
    kp <- if c then Just <$> freshNamed (syn "k") else pure Nothing
    pure (kp, i, d, h)
  let takes = [(kp, h) | (kp, _, _, h) <- rows]
  frs <- for (zip [0 ..] rows) \(j, (kp, i, d, h)) -> do
    cid <- newId
    let delim = case d of
          FDelim _ rs _ e -> FDelim i rs h e
          other -> other
        mine = case drop j takes of
          (_, t) : more -> (Nothing, t) : more
          [] -> []
    pure (maybe [] (\s -> [FParam cid i s mine]) kp ++ [delim])
  pure
    ( foldr push (KEnd beyond) (concat frs),
      [s | (Just s, _, _, _) <- rows],
      [(i, frameId d) | (_, i, d, _) <- rows]
    )

-- | A walk in which an escape to one of these frames is an escape to the
-- frame it stands for.
translating :: (Walk m) => [(FrameId, FrameId)] -> String -> m a -> m a
translating pairs what act = do
  attempt act >>= \case
    Right a -> pure a
    Left (Escape i why)
      | Just j <- lookup i pairs -> liftIO (throwIO (Escape j (what ++ why)))
      | otherwise -> liftIO (throwIO (Escape i why))

-- | What is waiting above a fused handler, as a residual function: these
-- frames given a value, then that handler's pure case, and so on out to
-- the end of the outermost handler, whose value it gives. Its parameters
-- are the value, the states of the handlers from that one out (a
-- parameter for each unknown part of the handlers given), and a
-- continuation parameter for each handler the flags say, as for the
-- function of a loop ('residualFnAs'). It is told its name before its body
-- is walked.
--
-- It uses the variables of where it is made, which the clean-up makes
-- parameters ('freeNeeds').
contFn :: (Walk m) => (Symbol -> m ()) -> [(FrameId, [Reference])] -> [KFrame] -> [KFrame] -> [Abs] -> [Bool] -> m Symbol
contFn register beyond seg ds tmpls conts = do
  rsym <- freshNamed (syn "resume")
  register rsym
  v <- freshNamed (syn "r")
  let leafMems = [m | t <- tmpls, Dyn _ m <- dynLeaves t]
      vm = case seg of
        FLet _ m _ _ _ : _ -> m
        _ -> BX
  hs <- traverse (\m -> freshNamed (syn (if m == UN then "n" else "s"))) leafMems
  let filled = evalState (traverse fillLeaves tmpls) (zipWith Dyn hs leafMems)
  (k0, kps, pairs) <- underDelims beyond conts ds filled
  outer <- get
  put outer {sLetNum = 1, sPending = Nothing}
  body <- translating pairs "in the rest of a body made a function, " (ret (foldr push k0 seg) (Dyn v vm))
  modify' \st ->
    st
      { sLetNum = sLetNum outer,
        sPending = sPending outer,
        sFns = (rsym, Lambda (vm : leafMems ++ map (const BX) kps) (ABTN.TAbss (v : hs ++ kps) body)) : sFns st
      }
  pure rsym

-- | A residual function for a call, from its key: an existing one, or a new
-- one whose body is the function's, specialized on what is known of the
-- arguments, with a parameter for each unknown part. Gives the function's
-- variable, the handlers as the function takes them, and, per argument and
-- then per handler, the values its call passes for those parameters.
--
-- The whistle: if a residual function for the same function is being built
-- further up with a key that embeds in this one (homeomorphic embedding,
-- 'embeds'), what is known is growing, as a continuation does in an
-- interpreter written in continuation-passing style. The parts of the
-- arguments where the two keys differ become unknown, passed from the call
-- as values, so that the keys stop growing.
--
-- Given fused handlers, the function runs under them ('residualCall'):
-- each handler is one more argument, and the body is walked under a frame
-- of its own for each ('underDelims'), with a continuation parameter above
-- the ones the flags say. The fused handlers beyond are out of its reach.
residualFnAs :: (Walk m) => [Bool] -> [(FrameId, [Reference])] -> [KFrame] -> Fn -> [Abs] -> m (Symbol, [Abs], [[Abs]])
residualFnAs conts beyond ds fn args0 = do
  env <- askEnv
  lim <- askLim
  building <- gets sBuilding
  let valued = or conts
      allArgs0 = args0 ++ [h | FDelim _ _ h _ <- ds]
      k0 = map keyOf allArgs0
      (allArgs1, leaves1) = case find (\(fn', ks) -> fn' == fn && ks /= k0 && length ks == length k0 && and (zipWith embeds ks k0)) building of
        Just (_, ks) -> Prelude.unzip (zipWith generalize ks allArgs0)
        Nothing -> (allArgs0, map dynLeaves allArgs0)
      -- a continuation takes whatever state the function ends with, so
      -- the numbers in a handler it is passed are unknown too
      (allArgs, leaves)
        | valued =
            let (as, hs) = splitAt (length args0) allArgs1
                (ls, hls) = splitAt (length args0) leaves1
                (hs', hls') = Prelude.unzip (zipWith (widened env) hs hls)
             in (as ++ hs', ls ++ hls')
        | otherwise = (allArgs1, leaves1)
      how
        | null ds = 0
        | otherwise = 5 + foldl' (\n c -> 2 * n + fromEnum c) 1 conts
      key = Key how [rs | FDelim _ rs _ _ <- ds] (fusedRefs beyond) fn (map keyOf allArgs)
      tmpls = drop (length args0) allArgs
  gets (M.lookup key . sMemo) >>= \case
    Just f -> pure (f, tmpls, leaves)
    Nothing -> do
      nfns <- gets (M.size . sMemo)
      when (nfns >= slFunctions lim) . liftIO . throwIO $ GiveUp "functions"
      -- named after the function it specializes, with a prime, so that it
      -- never reads as that function, which the code may also call: a
      -- local function by its binder, a group by its name in the codebase
      f <- case lambdaOf env fn of
        Just (_, locals)
          | Fn _ i <- fn,
            Just (v, _) <- find ((== i) . snd) locals,
            Var.User n <- Var.typeOf v ->
              freshNamed (syn (n <> "'"))
        _ | Fn r 0 <- fn, Just n <- seName env r -> freshNamed (syn (n <> "'"))
        _ -> freshNamed (syn "fn")
      modify' \s -> s {sMemo = M.insert key f (sMemo s)}
      case lambdaOf env fn of
        Nothing -> liftIO . throwIO $ GiveUp "no code"
        Just (Lambda _ (ABTN.TAbss vs body), locals) -> do
          let holes = concatMap dynLeaves allArgs
              -- a parameter is named after the function's own, when the
              -- whole argument is unknown, or else after the leaf's variable
              hints = concat $ zipWith hint (map Just vs ++ repeat Nothing) allArgs
              hint (Just v) Dyn {} = [v]
              hint _ a = [s | Dyn s _ <- dynLeaves a]
          params <- traverse freshNamed hints
          let mems = [m | Dyn _ m <- holes]
              allArgs' = evalState (traverse renameLeaves allArgs) params
              args' = take (length args0) allArgs'
              Fn r _ = fn
              e' = newEnv (localBinds r locals ++ zip vs args') False 0 []
          outer <- get
          put outer {sLetNum = 1, sBuilding = (fn, map keyOf allArgs) : sBuilding outer, sPending = Nothing}
          (body', kps) <- case ds of
            [] -> (,[]) <$> partialEval e' body (KEnd beyond)
            _ -> do
              (kb, kps, pairs) <- underDelims beyond conts ds (drop (length args0) allArgs')
              (,kps) <$> translating pairs "in a loop, " (partialEval e' body kb)
          modify' \s ->
            s
              { sLetNum = sLetNum outer,
                sBuilding = sBuilding outer,
                sPending = sPending outer,
                sFns = (f, Lambda (mems ++ map (const BX) kps) (ABTN.TAbss (params ++ kps) body')) : sFns s
              }
          pure (f, tmpls, leaves)
  where
    renameLeaves :: Abs -> State [Symbol] Abs
    renameLeaves = \case
      Dyn _ m -> state \case
        p : ps -> (Dyn p m, ps)
        [] -> error "residualFn: fewer parameters than unknown parts"
      Con r t fs -> Con r t <$> traverse renameLeaves fs
      Clo f as -> Clo f <$> traverse renameLeaves as
      a -> pure a

-- | A call of code that isn't walked, under one fused handler
-- (unison-runtime/src/Unison/Runtime/ANF/Specialize/design.md, "The bridge"): the
-- code makes real requests, and there is no real handler for them. So it
-- is called under one, the bridge, made of the fused handler's cases. The
-- bridge is passed the handler's state and what is waiting above the
-- handler as a closure ('contFn'), which it calls when the code is over.
-- The real @handle@ gives the fused one's value, with which the walk goes
-- on after it.
bridgeCall :: (Walk m) => Term -> K -> m Term
bridgeCall code k = case break isDelim (frames k) of
  (seg0, d@(FDelim _ rs _ _) : _) -> do
    let kout = dropK (length seg0 + 1) k
        seg = filter (not . isJoin) seg0
        beyond = fusedAll kout
    (hf, tmpl, leaves) <- bridgeFn False beyond d
    cont <- case seg of
      [FParam _ _ kp [(Nothing, t)]] | safeEq (keyOf t) (keyOf tmpl) -> pure (Left kp)
      _ -> Right <$> contFn (const (pure ())) beyond seg [d] [tmpl] [False]
    toVars k leaves \xs -> closures k [Just cont] \kxs -> do
      emitted k
      h <- freshNamed (syn "bridge")
      TName h (Right hf) (xs ++ kxs) <$> dynResult kout BX (THnd rs h Nothing code)
  _ -> giveUp "a bridge with no fused handler in reach"

-- | The bridge for a fused handler: a residual function that is a real
-- handler, of the handler's state, a continuation and a request. It is the
-- handler's own function walked on a request that isn't known ('match' on
-- 'SBridge'). A case that doesn't resume gives its value, which is the
-- @handle@'s; one that resumes does it under a bridge for the handler it
-- installs ('resumeBridge'); and when the code under the bridge is over,
-- the continuation is called with its value and the state. Keyed on what
-- is known of the handler, with the numbers in it unknown: its state
-- changes from one request to the next. Gives the function, the handler as
-- it takes it, and the values a use passes for its unknown parts.
--
-- What is known of the handler's state stays known in the bridge if every
-- case installs the handler with that state as it was. If one doesn't (a
-- state that changes), the bridge is made again with all of the state
-- unknown, which every state the handler is installed with then fits.
bridgeFn :: (Walk m) => Bool -> [(FrameId, [Reference])] -> KFrame -> m (Symbol, Abs, [Abs])
bridgeFn wide beyond d =
  askEnv >>= \env ->
    askLim >>= \lim -> case d of
      FDelim fid rs h00 _
        | h0@(Clo hfn _) <- opened env h00 -> do
            let general = \case
                  -- boxed or not is not kept: a state that starts as a known
                  -- number and is later an operation's argument is one state
                  Dyn {} -> state \case
                    l : ls' -> ((Dyn (Var.named "general") BX, [l]), ls')
                    [] -> error "bridgeFn: fewer values than unknown parts"
                  a@(Known v _)
                    | Just (g', caps) <- knownClosure env v -> general (Clo g' caps)
                    | otherwise -> pure (Dyn (Var.named "general") BX, [a])
                  Con r t gs -> (\rs' -> (Con r t (map fst rs'), concatMap snd rs')) <$> traverse general gs
                  Clo g' as -> (\rs' -> (Clo g' (map fst rs'), concatMap snd rs')) <$> traverse general as
                  a -> pure (a, [])
                (h, ls)
                  | wide = evalState (general h0) (dynLeaves h0)
                  | otherwise = widened env h0 (dynLeaves h0)
                key = Key (if wide then 4 else 3) [rs] (fusedRefs beyond) hfn [keyOf h]
            gets (M.lookup key . sMemo) >>= \case
              Just g -> pure (g, h, ls)
              Nothing -> do
                before <- get
                nfns <- gets (M.size . sMemo)
                when (nfns >= slFunctions lim) (giveUp "functions")
                g <- freshNamed (syn "bridge'")
                modify' \s -> s {sMemo = M.insert key g (sMemo s)}
                params <- traverse (\case Dyn x _ -> freshNamed x; _ -> freshNamed (syn "s")) (dynLeaves h)
                kp <- freshNamed (syn "k")
                req <- freshNamed (syn "request")
                rid <- newId
                let mems = [m | Dyn _ m <- dynLeaves h]
                    h' = evalState (fillLeaves h) (zipWith Dyn params mems)
                    b = Bridge {bFn = g, bKp = kp, bTmpl = h', bRefs = rs, bId = rid}
                outer <- get
                put outer {sLetNum = 1, sPending = Nothing}
                attempt (callHandler (newEnv [] False 0 []) h' (SBridge req b) (KEnd beyond)) >>= \case
                  Right body -> do
                    modify' \s2 ->
                      s2
                        { sLetNum = sLetNum outer,
                          sPending = sPending outer,
                          -- not counted against the size of the code: the bridge
                          -- is the handler's own code once, as the original has it
                          sEmitted = sEmitted outer,
                          sFns = (g, Lambda (mems ++ [BX, BX]) (ABTN.TAbss (params ++ [kp, req]) body)) : sFns s2
                        }
                    pure (g, h, ls)
                  Left (Escape i why)
                    | i == rid, not wide, why == otherShape -> put before >> bridgeFn True beyond d
                    | i == rid -> liftIO (throwIO (Escape fid ("in a bridge, " ++ why)))
                    | otherwise -> liftIO (throwIO (Escape i why))
        | otherwise -> escapeTo fid "a bridge for a handler that isn't a known function"
      _ -> giveUp "a bridge for a frame that isn't a handler"

-- | A value with the closures known as values inside it opened into their
-- functions and what they hold, so that it compares with one built while
-- specializing.
opened :: SpecEnv -> Abs -> Abs
opened env = \case
  Known v _ | Just (g, caps) <- knownClosure env v -> Clo g (map (opened env) caps)
  Con r t fs -> Con r t (map (opened env) fs)
  Clo g as -> Clo g (map (opened env) as)
  a -> a

-- | A handler as a function with a continuation parameter takes it
-- ('residualFnAs'), given the values for its unknown parts: with its
-- numbers unknown too, since a handler's state changes from one round of a
-- loop to the next, and the continuation must take whatever state the loop
-- ends with. Gives the values for the unknown parts it has then.
widened :: SpecEnv -> Abs -> [Abs] -> (Abs, [Abs])
widened env a0 = evalState (go a0)
  where
    go = \case
      a@Dyn {} -> state \case
        l : ls -> ((a, [l]), ls)
        [] -> error "widened: fewer values than unknown parts"
      a@(Known v _)
        | memOf a == UN -> pure (Dyn (Var.named "general") UN, [a])
        | Just (g, caps) <- knownClosure env v -> go (Clo g caps)
      Con r t fs -> (\rs -> (Con r t (map fst rs), concatMap snd rs)) <$> traverse go fs
      Clo g as -> (\rs -> (Clo g (map fst rs), concatMap snd rs)) <$> traverse go as
      a -> pure (a, [])

-- | The unknown parts of a value replaced, in order.
fillLeaves :: Abs -> State [Abs] Abs
fillLeaves = \case
  Dyn {} -> state \case
    a : as -> (a, as)
    [] -> error "fillLeaves: fewer values than unknown parts"
  Con r t fs -> Con r t <$> traverse fillLeaves fs
  Clo f as -> Clo f <$> traverse fillLeaves as
  a -> pure a

-- | The values of the unknown parts of a template in a value of its shape,
-- or Nothing if the value doesn't have its shape.
alignTo :: Abs -> Abs -> Maybe [Abs]
alignTo t a = case (t, a) of
  (Dyn {}, _) -> Just [a]
  (Con r tg fs, Con r' tg' gs)
    | r == r', tg == tg', length fs == length gs -> concat <$> zipWithM alignTo fs gs
  (Clo f as, Clo g bs)
    | f == g, length as == length bs -> concat <$> zipWithM alignTo as bs
  (Known v _, _) | safeEq (KKnown v) (keyOf a) -> Just []
  _ -> Nothing

-- | An argument generalized against an ancestor's key: the parts that
-- differ become unknown. Gives the argument as the residual function sees
-- it, and the values the call passes for its unknown parts.
generalize :: KArg -> Abs -> (Abs, [Abs])
generalize k a = case (k, a) of
  (_, Dyn {}) -> (a, [a])
  (KCon r t ks, Con r' t' fs)
    | r == r',
      t == t',
      length ks == length fs ->
        let (gs, ls) = Prelude.unzip (zipWith generalize ks fs) in (Con r t gs, concat ls)
  (KClo f ks, Clo f' as)
    | f == f',
      length ks == length as ->
        let (gs, ls) = Prelude.unzip (zipWith generalize ks as) in (Clo f gs, concat ls)
  _
    | safeEq k (keyOf a) -> (a, dynLeaves a)
    | otherwise -> (Dyn placeholder (memOf a), [a])
  where
    placeholder = Var.named "general"

-- | How a value is held.
memOf :: Abs -> Mem
memOf = \case
  Known v _ | unboxedVal v -> UN
  Dyn _ m -> m
  _ -> BX

-- | The same value, down to its variables.
sameAbs :: Abs -> Abs -> Bool
sameAbs a b = case (a, b) of
  (Dyn x _, Dyn y _) -> x == y
  (Known v _, Known w _) -> safeEq (KKnown v) (KKnown w)
  (Con r t fs, Con r' t' gs) -> r == r' && t == t' && length fs == length gs && and (zipWith sameAbs fs gs)
  (Clo f as, Clo g bs) -> f == g && length as == length bs && and (zipWith sameAbs as bs)
  _ -> False

-- | The most that is known of both values, with a hole ('joinHole') where
-- they differ, if making that a hole loses little: one of them is unknown
-- there already, or both are numbers, or constructors with no fields (a
-- Boolean). Nothing if they differ in anything else that is known, such as
-- a piece of an interpreted program: code that went on without knowing
-- which it has would have to interpret it.
lubAbs :: Abs -> Abs -> Maybe Abs
lubAbs a b = case (a, b) of
  _ | sameAbs a b -> Just a
  (Con r t fs, Con r' t' gs)
    | r == r', t == t', length fs == length gs -> Con r t <$> zipWithM lubAbs fs gs
    | r == r', null fs, null gs -> hole
  (Con r t fs, Known v _)
    | Just (t', vs) <- knownData v,
      t == t',
      length fs == length vs ->
        Con r t <$> zipWithM lubAbs fs [Known x Nothing | x <- vs]
  (Known v _, Con r t gs)
    | Just (t', vs) <- knownData v,
      t == t',
      length gs == length vs ->
        Con r t <$> zipWithM lubAbs [Known x Nothing | x <- vs] gs
  (Clo f as, Clo g bs)
    | f == g, length as == length bs -> Clo f <$> zipWithM lubAbs as bs
  (Dyn {}, _) | material b -> hole
  (_, Dyn {}) | material a -> hole
  (Known v _, Known w _)
    | memOf a == UN, memOf b == UN -> hole
    | Just (_, []) <- knownData v, Just (_, []) <- knownData w -> hole
  _ -> Nothing
  where
    hole = Just (Dyn joinHole (memOf a))

joinHole :: Symbol
joinHole = Var.named "join hole"

-- | The holes of a template filled, in order.
fillHoles :: Abs -> State [Abs] Abs
fillHoles = \case
  Dyn h _ | h == joinHole -> state \case
    a : as -> (a, as)
    [] -> error "fillHoles: fewer values than holes"
  Con r t fs -> Con r t <$> traverse fillHoles fs
  Clo f as -> Clo f <$> traverse fillHoles as
  a -> pure a

-- | What a value has where a template has holes.
atHoles :: Abs -> Abs -> [Abs]
atHoles t a = case (t, a) of
  (Dyn h _, _) | h == joinHole -> [a]
  (Con _ _ fs, Con _ _ gs) -> concat (zipWith atHoles fs gs)
  (Con _ _ fs, Known v _) | Just (_, vs) <- knownData v -> concat (zipWith atHoles fs [Known x Nothing | x <- vs])
  (Clo _ as, Clo _ bs) -> concat (zipWith atHoles as bs)
  _ -> []

-- | Whether a value can be put in a variable: not a request or a
-- continuation of a fused handler.
material :: Abs -> Bool
material = \case
  SReq {} -> False
  SPure {} -> False
  SKont {} -> False
  SBridge {} -> False
  Con _ _ fs -> all material fs
  Clo _ as -> all material as
  _ -> True

-- | Homeomorphic embedding of keys: the first is the second with parts
-- removed or grown. A literal embeds one at least as big (a natural's value,
-- an integer's magnitude, a text's length), so that a known counter going
-- down never counts as growing.
--
-- It is tried first with no table, for a fixed number of steps
-- ('embedsWithin'), which decides nearly every pair. Past that the answer
-- for a pair of subterms is kept ('embedsTabled'), so each pair is decided
-- once: the time is the product of the two sizes (times a logarithm for
-- the table). Without a table the same pair is reached along many paths,
-- by coupling then diving and by diving then coupling, and the time is
-- exponential in the depth.
embeds :: KArg -> KArg -> Bool
embeds a0 b0 = case embedsWithin embedsSteps a0 b0 of
  Finished r _ -> r
  OutOfSteps -> embedsTabled a0 b0

-- | The steps 'embeds' takes without a table before it starts again with
-- one. Nearly every pair is decided in a few steps: the keys are equal, or
-- differ at the top.
embedsSteps :: Int
embedsSteps = 1000

-- | An answer and the steps left, or none in the steps given.
data Within = Finished !Bool !Int | OutOfSteps

-- | 'embeds' with no table, giving up after the given number of steps: a
-- step is a pair of subterms looked at, and with no table a pair may be
-- looked at many times.
embedsWithin :: Int -> KArg -> KArg -> Within
embedsWithin steps a b
  | steps <= 0 = OutOfSteps
  | otherwise = case couple of
      Finished False left -> case b of
        KCon _ _ ys -> dive left ys
        KClo _ ys -> dive left ys
        _ -> Finished False left
      answer -> answer
  where
    couple = case (a, b) of
      (KHole _, _) -> Finished True (steps - 1)
      (KKont _, KKont _) -> Finished True (steps - 1)
      (KKnown v, KKnown w) -> Finished (knownEmbeds v w) (steps - 1)
      (KCon r t xs, KCon r' t' ys) | r == r', t == t' -> both (steps - 1) xs ys
      (KClo f xs, KClo g ys) | f == g -> both (steps - 1) xs ys
      _ -> Finished False (steps - 1)
    both left = curry \case
      ([], []) -> Finished True left
      (x : xs, y : ys) -> case embedsWithin left x y of
        Finished True left' -> both left' xs ys
        answer -> answer
      _ -> Finished False left
    dive left = \case
      [] -> Finished False left
      y : ys -> case embedsWithin left a y of
        Finished False left' -> dive left' ys
        answer -> answer

-- | 'embeds' with the answer for each pair of subterms kept.
embedsTabled :: KArg -> KArg -> Bool
embedsTabled a0 b0 = evalState (go na nb) IM.empty
  where
    (na, _) = numbered 0 a0
    (nb, width) = numbered 0 b0
    go :: Numbered -> Numbered -> State (IM.IntMap Bool) Bool
    go x@(Numbered i _ _) y@(Numbered j _ _) =
      gets (IM.lookup slot) >>= \case
        Just r -> pure r
        Nothing -> do
          r <- orM (couple x y) (dive x y)
          r <$ modify' (IM.insert slot r)
      where
        slot = i * width + j
    couple (Numbered _ a xs) (Numbered _ b ys) = case (a, b) of
      (KHole _, _) -> pure True
      (KKont _, KKont _) -> pure True
      (KKnown v, KKnown w) -> pure (knownEmbeds v w)
      (KCon r t _, KCon r' t' _) | r == r', t == t', length xs == length ys -> allM (zip xs ys)
      (KClo f _, KClo g _) | f == g, length xs == length ys -> allM (zip xs ys)
      _ -> pure False
    dive x (Numbered _ _ ys) = anyM x ys
    orM p q = p >>= \r -> if r then pure True else q
    allM = \case
      [] -> pure True
      (x, y) : rest -> go x y >>= \r -> if r then allM rest else pure False
    anyM x = \case
      [] -> pure False
      y : rest -> go x y >>= \r -> if r then pure True else anyM x rest

-- | A known value embeds one at least as big, and otherwise only an equal
-- one.
knownEmbeds :: Val -> Val -> Bool
knownEmbeds v w = case (v, w) of
  (NatVal x, NatVal y) -> x <= y
  (IntVal x, IntVal y) -> abs x <= abs y
  (BoxedVal (TextC x), BoxedVal (TextC y)) -> Util.Text.size x <= Util.Text.size y
  (DoubleVal _, DoubleVal _) -> True
  _ -> sameBoxed v w || safeEq (KKnown v) (KKnown w)

-- | Equality of keys that can't fail: comparing known values of different
-- types is an error in the runtime's equality, and counts as different.
safeEq :: KArg -> KArg -> Bool
safeEq x y = unsafePerformIO $ either (\(_ :: SomeException) -> False) id <$> Control.Exception.try (Control.Exception.evaluate (x == y))
{-# NOINLINE safeEq #-}

-- | A key with its subterms numbered from the given number, in order, and
-- the next number free. A known value is one subterm.
data Numbered = Numbered !Int KArg [Numbered]

numbered :: Int -> KArg -> (Numbered, Int)
numbered i k = (Numbered i k kids, next)
  where
    (kids, next) = case k of
      KCon _ _ xs -> children xs
      KClo _ xs -> children xs
      _ -> ([], i + 1)
    children xs = swap (mapAccumL (\n x -> swap (numbered n x)) (i + 1) xs)
    swap (x, y) = (y, x)

keyOf :: Abs -> KArg
keyOf = \case
  SReq {} -> KHole BX
  SPure {} -> KHole BX
  SKont (Kont kid _ _ _) -> KKont kid
  SBridge {} -> KHole BX
  Known v _ -> KKnown v
  Con r t fs -> KCon r t (map keyOf fs)
  Clo f as -> KClo f (map keyOf as)
  Dyn _ m -> KHole m

dynLeaves :: Abs -> [Abs]
dynLeaves = \case
  a@Dyn {} -> [a]
  Con _ _ fs -> concatMap dynLeaves fs
  Clo _ as -> concatMap dynLeaves as
  _ -> []

-- | A call of @specialize.boundary@: the call of its function on the rest
-- of its arguments stays a call.
boundary :: (Walk m) => E -> [Abs] -> K -> m Term
boundary _ as k =
  guardFused k "specialize.boundary" >> case as of
    -- a top-level function, with what it has been applied to so far: a
    -- call of the original, not of a specialization on those arguments
    Clo (Fn r 0) caps : xs -> toVars k (caps ++ xs) \vs -> dynResult k BX (TApp (FComb r) vs)
    f : xs -> do
      -- a closure known entirely is called as the value it is. One of a
      -- local function with something unknown captured has no name in the
      -- original code to call it by, and is specialized on what it
      -- captured ('toVar').
      whole <- allKnown [f]
      let fn = case whole of
            Just [v] -> Known v Nothing
            _ -> f
      toVarApp k fn xs \g vs -> dynResult k BX (TApp (FVar g) vs)
    [] -> liftIO . throwIO $ GiveUp "boundary of nothing"

-- | A primitive: run it when its arguments are known, otherwise keep it.
prim :: (Walk m) => E -> Either POp ForeignFunc -> [Abs] -> K -> m Term
prim _ p as k =
  allKnown as >>= \case
    Just vs ->
      askEnv >>= \env ->
        liftIO (sePrim env p vs) >>= \case
          Just r -> ret k (Known r Nothing)
          Nothing -> keep
    Nothing -> keep
  where
    keep = toVars k as \xs -> dynPrim k (TApp (FPrim p) xs)

-- | A match. On something known, the arm it takes; on something unknown, a
-- residual match whose arms are specialized, each knowing which
-- constructor the scrutinee is.
match :: (Walk m) => E -> Symbol -> Branched Reference Term -> K -> m Term
match e v br k = case (look e v, br) of
  -- a fused handler given a request: its case for it, with the request's
  -- continuation pending for the case's shift
  (SReq r t args kont, MatchRequest arms _)
    | Just cs <- lookup r arms,
      Just (_, ABTN.TAbss vs body) <- EC.lookup t cs,
      length vs == length args -> do
        modify' \st -> st {sPending = Just (PKont kont, r)}
        partialEval (foldr (uncurry bind) e (zip vs args)) body k
    | otherwise -> guardFused k "a request its handler has no case for" >> giveUp "a request its handler has no case for"
  -- a fused handler given its body's value: the pure case
  -- (the pure case binds the value, @{ a } -> ...@)
  -- A bridge's handler given its request, which is unknown: a real match
  -- on it. Each case is the fused handler's own, with the handler's frame
  -- gone while it runs as for a request made while specializing, and a
  -- continuation that is the real one ('resumeBridge'). The pure case is
  -- not the handler's: the code under the bridge is over, not the handle,
  -- so it calls the bridge's continuation with the value and the
  -- handler's state.
  (SBridge req b, MatchRequest arms _) -> do
    arms' <- for arms \(r, cs) ->
      (r,) . EC.mapFromList <$> for (EC.mapToList cs) \(t, (ms, ABTN.TAbss vs body)) -> do
        vs' <- traverse freshNamed vs
        modify' \st -> st {sPending = Just (PBridge b, r)}
        body' <- partialEval (foldr (uncurry bind) e (zip vs (zipWith Dyn vs' ms))) body k
        pure (t, (ms, ABTN.TAbss vs' body'))
    res <- freshNamed (syn "r")
    pureArm <- toVars k (dynLeaves (bTmpl b)) \ls -> pure (TApp (FVar (bKp b)) (res : ls))
    pure (TMatch req (MatchRequest arms' (ABTN.TAbs res pureArm)))
  (SPure a, MatchRequest _ df) -> case df of
    ABTN.TAbs u body -> partialEval (bind u a e) body k
    _ -> partialEval (bind v a e) df k
  (Con _ t fs, MatchData _ cs df)
    | Just (_, ABTN.TAbss vs body) <- EC.lookup t cs,
      length vs == length fs ->
        partialEval (foldr (uncurry bind) e (zip vs fs)) body k
    | Nothing <- EC.lookup t cs, Just d <- df -> partialEval e d k
  (Known x _, MatchData _ cs df)
    | Just (t, fs) <- knownData x ->
        case EC.lookup t cs of
          Just (_, ABTN.TAbss vs body)
            | length vs == length fs ->
                partialEval (foldr (uncurry bind) e (zip vs [Known f Nothing | f <- fs])) body k
          Nothing | Just d <- df -> partialEval e d k
          _ -> dynamic
  (Known x _, MatchIntegral cs df) | Just n <- knownIntegral x -> litArm (EC.lookup n cs) df
  (Known x _, MatchNumeric _ cs df) | Just n <- knownIntegral x -> litArm (EC.lookup n cs) df
  (Known (BoxedVal (TextC s)) _, MatchText cs df) -> litArm (M.lookup s cs) df
  (Known (BoxedVal (BytesC b)) _, MatchBytes cs df) -> litArm (M.lookup b cs) df
  _ -> dynamic
  where
    litArm (Just body) _ = partialEval e body k
    litArm Nothing (Just d) = partialEval e d k
    litArm Nothing Nothing = dynamic
    under = e {eUnderDyn = True}
    dynamic = askLim >>= \lim -> dynamicIf (slJoin lim)
    dynamicIf joins
      -- the arms end the code being made
      | isEnd k = dynamicWith k pure
      | joins = joined
      -- under a fused handler, the rest of the walk goes into each arm, so
      -- that a request in an arm has all of its continuation
      | fusedNow = dynamicWith k pure
      | otherwise = dynamicWith (stop k) (dynResult k BX)
    fusedNow = not (null (inReach k))
    -- The rest of the walk as a join point: a residual function of the
    -- match's value, which each arm calls at its end. The arms are walked
    -- first, each leaving a placeholder where it reaches the rest
    -- ('joinAt'); the values they give are generalized together into the
    -- join point's parameters; then the rest is walked once.
    --
    -- The rest depends on the handlers in force, so an arm can share it
    -- only if its continuation at its end stands for the one at the match
    -- ('standFor'): the same frames, with handlers that cases installed as
    -- their last act to go on under, which differ in their state. The
    -- states are generalized together too, and passed to the join point.
    -- Any other arm gets its own copy of the rest.
    --
    -- With no fused handler the rest could be a let's body, the match
    -- bound to a variable, and it is when the arms' values have nothing
    -- known in common. When they do (each gives a function of the same
    -- code, or the same constructor), a join point keeps that for the
    -- rest, where a variable would lose it.
    joined = do
      env <- askEnv
      jid <- newId
      let m = kMem k
      modify' \st -> st {sJoins = M.insert jid (k, []) (sJoins st)}
      code <- dynamicWith (push (FJoin jid) k) pure
      recs <- gets (maybe [] snd . M.lookup jid . sJoins)
      modify' \st -> st {sJoins = M.delete jid (sJoins st)}
      case recs of
        [] -> pure code
        _
          | not fusedNow,
            all (\(_, a, _) -> plain env a) recs -> do
              -- nothing known in any arm's value: the match bound to a variable
              vals <- for recs \(ph, a, _) -> (ph,) <$> toVar k a (pure . TVar)
              -- an arm that reached here through an inner join point left its
              -- placeholder in that function
              let patch = substVars (M.fromList vals)
              modify' \st -> st {sFns = [(f, Lambda ms (ABTN.TAbss ps (patch bd))) | (f, Lambda ms (ABTN.TAbss ps bd)) <- sFns st]}
              dynResult k m (returnBound (patch code))
        _ -> do
          -- the arms that can share a join point, in groups: one group if
          -- they all agree on what is known ('lubAbs')
          let groups = foldr addTo [] recs
              addTo rec@(_, a, hs) = \case
                [] -> [((a, hs), [rec])]
                g@((t, ths), rs) : gs
                  | length ths == length hs,
                    Just t' <- lubAbs t a,
                    Just ths' <- zipWithM lubAbs ths hs ->
                      ((t', ths'), rec : rs) : gs
                  | otherwise -> g : addTo rec gs
          made <- for groups \((tmpl, htmpls), grecs) -> do
            let holeMems = [hm | t <- tmpl : htmpls, Dyn h hm <- dynLeaves t, h == joinHole]
            holes <- traverse (\hm -> freshNamed (syn (if hm == UN then "n" else "r"))) holeMems
            let (res, hsNew) = evalState ((,) <$> fillHoles tmpl <*> traverse fillHoles htmpls) (zipWith Dyn holes holeMems)
            -- the rest runs under the handlers at the match, each with the
            -- state its parameters give
            body <- ret (setHandlers k hsNew) res
            j <- freshNamed (syn "join")
            -- a function takes at least one argument
            (params, pmems, call) <- case holes of
              [] -> do
                u <- freshNamed (syn "nil")
                u' <- freshNamed (syn "nil")
                pure ([u'], [BX], \_ -> TLets Direct [u] [BX] (TCon unitRef (CTag 0) []) (TApp (FVar j) [u]))
              _ -> pure (holes, holeMems, TApp (FVar j))
            calls <- for grecs \(ph, a, hs) ->
              (ph,) <$> toVars k (atHoles tmpl a ++ concat (zipWith atHoles htmpls hs)) (pure . call)
            pure (calls, (j, Lambda pmems (ABTN.TAbss params body)))
          let patch = substVars (M.fromList (concatMap fst made))
          -- a placeholder is in another function when the rest was reached
          -- from an inner join point
          modify' \st ->
            st
              { sJoinFns = foldr (S.insert . fst . snd) (sJoinFns st) made,
                sFns =
                  map snd made
                    ++ [(f, Lambda ms (ABTN.TAbss ps (patch bd))) | (f, Lambda ms (ABTN.TAbss ps bd)) <- sFns st]
              }
          pure (patch code)
    -- a value with nothing known that a variable wouldn't keep: unknown,
    -- or a literal
    plain env = \case
      Dyn {} -> True
      Known v _ -> isNothing (knownData v) && isNothing (knownClosure env v)
      _ -> False
    dynamicWith kk finish = toVar k (look e v) \x -> do
      emitted k
      let arm e' body = partialEval e' body kk
      br' <- case br of
        MatchData r cs df ->
          MatchData r
            <$> (EC.mapFromList <$> traverse (dataArm arm r) (EC.mapToList cs))
            <*> traverse (arm under) df
        MatchIntegral cs df -> MatchIntegral <$> traverse (arm under) cs <*> traverse (arm under) df
        MatchNumeric r cs df -> MatchNumeric r <$> traverse (arm under) cs <*> traverse (arm under) df
        MatchText cs df -> MatchText <$> traverse (arm under) cs <*> traverse (arm under) df
        MatchBytes cs df -> MatchBytes <$> traverse (arm under) cs <*> traverse (arm under) df
        MatchRequest arms df ->
          MatchRequest
            <$> traverse (\(r, cs) -> (r,) . EC.mapFromList <$> traverse (requestArm arm) (EC.mapToList cs)) arms
            <*> pureArm arm df
        MatchEmpty -> giveUp "a match with no cases"
        MatchRec {} -> giveUp "a match on a record"
        MatchSum {} -> giveUp "a match on a sum"
      finish (TMatch x br')
    dataArm arm r (t, (ms, ABTN.TAbss vs body)) = do
      vs' <- traverse freshNamed vs
      let fields = zipWith Dyn vs' ms
          e' = foldr (uncurry bind) (bind v (Con r t fields) under) (zip vs fields)
      body' <- arm e' body
      pure (t, (ms, ABTN.TAbss vs' body'))
    -- the pure case of a handler binds the value
    pureArm arm = \case
      ABTN.TAbs u body -> do
        u' <- freshNamed u
        ABTN.TAbs u' <$> arm (bind u (Dyn u' BX) under) body
      body -> arm under body
    requestArm arm (t, (ms, ABTN.TAbss vs body)) = do
      vs' <- traverse freshNamed vs
      let e' = foldr (uncurry bind) under (zip vs (zipWith Dyn vs' ms))
      body' <- arm e' body
      pure (t, (ms, ABTN.TAbss vs' body'))

giveUp :: (Walk m) => String -> m a
giveUp = liftIO . throwIO . GiveUp

-- | Counts a let or a match generated. Past the budget ('slOutput'), a
-- fused handler in force is given up on (it copies the rest of the walk
-- into each arm of an unknown match, which is what grows the code), its
-- handler kept and the count rolled back with the rest of the state; with
-- none in force, the specialization is ('specializeLambda' then tries once
-- more with no handler fused).
emitted :: (Walk m) => K -> m ()
emitted k = do
  n <- gets sEmitted
  lim <- asks (slOutput . cLim)
  when (n >= lim) (guardFused k tooBig >> giveUp tooBig)
  modify' \s -> s {sEmitted = n + 1}

jumpCont :: Reference
jumpCont = Builtin "jumpCont"

-- | Escapes to the innermost fused handler, if there is one: the code
-- about to be produced could perform its requests unseen.
guardFused :: (Walk m) => K -> String -> m ()
guardFused k why = case innermost k of
  Just fid -> escapeTo fid why
  Nothing -> pure ()

escapeTo :: (Walk m) => FrameId -> String -> m a
escapeTo i why = liftIO (throwIO (Escape i why))

otherShape :: String
otherShape = "a bridge's case resuming under a handler of another shape"

-- | A request. One a fused handler in reach handles: the handler's case
-- for it, whose value is the @handle@'s, with the frames between the
-- request and the handler as the request's continuation. One for a fused
-- handler out of reach (outside a kept handler, or outside the residual
-- function being made) can't be handled from here, and escapes. Any other
-- is kept.
request :: (Walk m) => E -> Reference -> CTag -> [Abs] -> K -> m Term
request e r t args k = go k []
  where
    go k' above = case k' of
      KEnd bs -> case find (elem r . snd) bs of
        Just (fid, _) -> escapeTo fid "a request under a kept handler"
        Nothing -> toVars k args \xs -> dynResult k BX (TReq r t xs)
      KPush _ _ (FDelim fid rs h _) below | r `elem` rs -> do
        FrameId n <- newId
        let kid = KontId n
            handled multi = callHandler e h (SReq r t args (Kont kid fid multi (KFrames (reverse above)))) below
        -- with the continuation's frames walked where it is resumed, if it
        -- is resumed once; if it turns out to be resumed again ('Reify'),
        -- back to here, and with every resumption a call
        st0 <- get
        attempt (handled False) >>= \case
          Right code -> pure code
          Left (Reify kid')
            | kid' == kid -> put st0 >> handled True
            | otherwise -> liftIO (throwIO (Reify kid'))
      KPush _ _ f below -> go below (f : above)

-- | A fused handler applied to a request or to its body's value.
callHandler :: (Walk m) => E -> Abs -> Abs -> K -> m Term
callHandler e h arg k =
  askEnv >>= \env -> case h of
    Clo fn@(Fn r _) caps
      | Just (lam@(Lambda _ (ABTN.TAbss vs body)), locals) <- lambdaOf env fn,
        length caps + 1 == lamArity lam ->
          partialEval (newEnv (localBinds r locals ++ zip vs (caps ++ [arg])) False (eDepth e + 1) (eStack e)) body k
    Known v _ | Just (fn, caps) <- knownClosure env v -> callHandler e (Clo fn caps) arg k
    _ -> guardFused k "a handler that isn't a known function" >> giveUp "a fused handler that isn't a known function"

-- | A kept handler's body as the compiler makes one: a call. A
-- continuation captured under the handler holds the stack down to the
-- @handle@ and no further, and it may be resumed with more or less stack
-- below it, so the code it runs must not use a variable of the frame the
-- @handle@ is in: those are found by their distance down the stack. So the
-- body becomes a residual function of the variables it uses from outside,
-- and what is under the @handle@ is a call of it. A body that only builds
-- values and then makes one call stays as it is: it has read its variables
-- before anything can capture.
handledBody :: (Walk m) => E -> Term -> (Term -> Term) -> m Term
handledBody e body handle
  | straight body = pure (handle body)
  | otherwise = do
      let mems = M.fromList [(x, m) | a <- M.elems (eVars e), Dyn x m <- dynLeaves a]
          outside = [(x, m) | x <- S.toList (ABTN.freeVars body), Just m <- [M.lookup x mems]]
      f <- freshNamed (syn "handled")
      case outside of
        -- a function takes at least one argument
        [] -> do
          u <- freshNamed (syn "nil")
          u' <- freshNamed (syn "nil")
          modify' \st -> st {sFns = (f, Lambda [BX] (ABTN.TAbss [u'] body)) : sFns st}
          pure (TLets Direct [u] [BX] (TCon unitRef (CTag 0) []) (handle (TApp (FVar f) [u])))
        _ -> do
          modify' \st -> st {sFns = (f, Lambda (map snd outside) (ABTN.TAbss (map fst outside) body)) : sFns st}
          pure (handle (TApp (FVar f) (map fst outside)))
  where
    straight = \case
      TApp {} -> True
      TVar {} -> True
      TLets Direct _ _ bn bo -> value bn && straight bo
      TName _ _ _ bo -> straight bo
      _ -> False
    value = \case
      TLit {} -> True
      TBLit {} -> True
      TCon {} -> True
      _ -> False

-- | Resuming a continuation captured while specializing: its frames go
-- back on the continuation here, and the walk goes on from the request
-- with the value as its result. The handler the case installed around the
-- resumption, if any, is the frame under them.
--
-- A continuation resumed more than once is a residual function instead,
-- made once and called at each resumption ('Reify'): its frames given a
-- value, run to the end of the outermost fused handler in reach, as the
-- function of a loop is ('residualCall'), and passed the same things.
resume :: (Walk m) => Kont -> Abs -> K -> m Term
resume (Kont kid _ multi body) v k = case body of
  KReal kr b -> resumeBridge b kr v k
  KFrames fs
    -- with no fused handler in reach there is nothing to run it under
    | null (inReach k) -> walked fs
    | multi -> called fs
    | otherwise -> do
        again <- gets (S.member kid . sResumed)
        when again (liftIO (throwIO (Reify kid)))
        walked fs
  where
    walked fs = do
      modify' \st -> st {sResumed = S.insert kid (sResumed st)}
      ret (foldr push k fs) v
    called fs = do
      env <- askEnv
      let (tmpls, lss) = Prelude.unzip [widened env h0 (dynLeaves h0) | FDelim _ _ h _ <- ds, let h0 = opened env h]
          key = (kid, map keyOf tmpls, conts, fusedRefs beyond)
      rsym <-
        gets (M.lookup key . sKontFns) >>= \case
          Just f -> pure f
          Nothing -> contFn (\f -> modify' \st -> st {sKontFns = M.insert key f (sKontFns st)}) beyond fs ds tmpls conts
      ks <- contsFor beyond segs tmpls conts
      toVar k v \x -> toVars k (concat lss) \ls -> closures k ks \kxs ->
        dynResult kout BX (TApp (FVar rsym) (x : ls ++ kxs))
    kd = reverse (dropWhile (not . isDelim) (reverse (frames k)))
    kout = dropK (length kd) k
    beyond = fusedAll kout
    segs = segments (filter (not . isJoin) kd)
    ds = map snd segs
    conts = scanl1 (||) (map (not . null . fst) segs)

-- | Resuming the continuation of a request a bridge's handler was given:
-- the real continuation, under a bridge for the handler the case installed
-- around the resumption, with the continuation the bridge was given. That
-- @handle@ gives what the case's own would, so the case goes on with it.
resumeBridge :: (Walk m) => Bridge -> Symbol -> Abs -> K -> m Term
resumeBridge b kr v k = do
  env <- askEnv
  case k of
    KPush _ _ (FDelim _ rs h _) below
      | rs == bRefs b -> case alignTo (bTmpl b) (opened env h) of
          Just ls
            | and (zipWith (\t l -> memOf t == BX || memOf l == UN) (dynLeaves (bTmpl b)) ls) ->
                toVar k v \x -> toVars k ls \xs -> do
                  h' <- freshNamed (syn "bridge")
                  emitted k
                  TName h' (Right (bFn b)) (xs ++ [bKp b])
                    <$> dynResult below BX (THnd rs h' Nothing (TApp (FComb jumpCont) [kr, x]))
          _ -> escapeTo (bId b) otherShape
    _ -> escapeTo (bId b) "a case that resumes code under a bridge with no handler of its own installed around it"

-- | A handler over a body. If everything the term uses is known, it runs.
-- If the handler is a known function over abilities builtins can't
-- request, it is fused: it becomes a frame of the continuation, and
-- requests the walk reaches are handled as it goes. Otherwise, or if
-- fusing escapes, the handler stays and the body under it is specialized,
-- its requests kept.
handler :: (Walk m) => E -> Term -> [Reference] -> Symbol -> Term -> K -> m Term
handler e t rs h body k =
  askEnv >>= \env ->
    askLim >>= \lim ->
      runIfKnown e t >>= \case
        Just v -> ret k (Known v Nothing)
        Nothing
          | slFuse lim, fusable env (look e h) -> fused
          | otherwise -> kept
  where
    fusable env = \case
      Clo fn _ -> all ordinaryAbility rs && isJust (lambdaOf env fn)
      Known v _ -> all ordinaryAbility rs && isJust (knownClosure env v)
      _ -> False
    ordinaryAbility r = case r of
      Builtin _ -> False
      _ -> r /= exceptionRef
    -- A kept handler is left in the output as a real @handle@. Every fused
    -- handler is out of reach of its body: a request made there for one of
    -- them would have to pass through a real handler, which the walk can't
    -- follow.
    kept = toVar k (look e h) \h' -> do
      body' <- partialEval e body (stop k)
      code <- handledBody e body' (THnd rs h' Nothing)
      dynResult k BX code
    fused = do
      fid <- newId
      s0 <- get
      attempt (partialEval e body (push (FDelim fid rs (look e h) e) k)) >>= \case
        Right code -> pure code
        Left (Escape i why)
          | i == fid -> do
              put s0
              env <- askEnv
              liftIO (seNote env ("a handler kept: " ++ why))
              kept
          | otherwise -> liftIO (throwIO (Escape i why))

-- | The constructor tag and fields of a known data value.
knownData :: Val -> Maybe (CTag, [Val])
knownData = \case
  BoxedVal (DataC t vs) -> Just (CTag (fromIntegral (maskTags t)), vs)
  _ -> Nothing

knownIntegral :: Val -> Maybe Word64
knownIntegral = \case
  NatVal n -> Just n
  IntVal i -> Just (fromIntegral i)
  CharVal c -> Just (fromIntegral (ord c))
  _ -> Nothing

-- | Every value known, as values: constructors and closures with every
-- part known are built.
allKnown :: (Walk m) => [Abs] -> m (Maybe [Val])
allKnown as
  | all fullyKnown as = sequence <$> traverse (knownVal) as
  | otherwise = pure Nothing

knownVal :: (Walk m) => Abs -> m (Maybe Val)
knownVal = \case
  Known v _ -> pure (Just v)
  Con r t fs ->
    allKnown fs >>= \case
      Just vs -> askEnv >>= \env -> liftIO (seData env r t vs)
      Nothing -> pure Nothing
  Clo (Fn r i) as ->
    allKnown as >>= \case
      Just vs -> askEnv >>= \env -> liftIO (seClosure env r i vs)
      Nothing -> pure Nothing
  _ -> pure Nothing

toVarApp :: (Walk m) => K -> Abs -> [Abs] -> (Symbol -> [Symbol] -> m Term) -> m Term
toVarApp k0 f as k = toVar k0 f \g -> toVars k0 as (k g)

toVars :: (Walk m) => K -> [Abs] -> ([Symbol] -> m Term) -> m Term
toVars _ [] k = k []
toVars k0 (a : as) k = toVar k0 a \x -> toVars k0 as \xs -> k (x : xs)

-- | A value in a variable of the output: an unknown one is already there;
-- a known literal is a literal; a constructor is built; a closure is
-- built, of a residual function when its function is a local one; any
-- other known value is a constant, a parameter of every residual function.
-- Given the continuation at the place, for the fused handlers in force
-- ('guardFused').
toVar :: (Walk m) => K -> Abs -> (Symbol -> m Term) -> m Term
toVar k0 a k = case a of
  Dyn x _ -> k x
  SReq {} -> guardFused k0 "a request used as a value" >> giveUp "a request as a value"
  SPure {} -> guardFused k0 "a handler's pure case used as a value" >> giveUp "a handler's pure case as a value"
  SBridge _ b -> escapeTo (bId b) "a bridge's request used as a value"
  SKont (Kont _ _ _ (KReal _ b)) -> escapeTo (bId b) "a bridge's continuation used as a value"
  SKont (Kont _ fid _ _) -> escapeTo fid "a continuation used as a value"
  Known _ (Just s) -> k s
  Known v Nothing -> case v of
    NatVal n -> lit "lit" UN (TLit (N n))
    IntVal i -> lit "lit" UN (TLit (I (fromIntegral i)))
    DoubleVal d -> lit "lit" UN (TLit (F d))
    CharVal c -> lit "lit" UN (TLit (C c))
    BoxedVal (TextC t) -> lit "lit" BX (TBLit (T t))
    _ -> do
      s <- freshNamed (syn "c")
      modify' \st -> st {sConsts = (s, v) : sConsts st}
      k s
  Con r t fs -> toVars k0 fs \xs -> lit "con" BX (TCon r t xs)
  -- an entry over unknown values only: a closure of the original code
  Clo (Fn r 0) as | all isDyn as -> toVars k0 as \xs -> name (Left r) xs
  -- otherwise a closure of a residual function specialized on what is
  -- known of the captured values, whose remaining parameters are holes
  Clo fn@(Fn r i) as -> do
    guardFused k0 "a closure of a function specialized on what it captures"
    env <- askEnv
    case lambdaOf env fn of
      Nothing
        | i == 0 -> toVars k0 as \xs -> name (Left r) xs
        | otherwise -> liftIO . throwIO $ GiveUp "a local function with no code"
      Just (Lambda ms (ABTN.TAbss vs _), _) -> do
        holes <- zipWithM (\v m -> (`Dyn` m) <$> freshNamed v) (drop (length as) vs) (drop (length as) ms)
        (f, leaves) <- residualFn k0 fn (as ++ holes)
        toVars k0 (concat (take (length as) leaves)) \xs -> name (Right f) xs
  where
    lit nm m code = do
      emitted k0
      x <- freshNamed (syn nm)
      rest <- k x
      pure (TLets Direct [x] [m] code rest)
    name f xs = do
      emitted k0
      x <- freshNamed (syn "clo")
      rest <- k x
      pure (TName x f xs rest)
    isDyn Dyn {} = True
    isDyn _ = False

-- | A term whose free variables are all known, run on the interpreter.
runIfKnown :: (Walk m) => E -> Term -> m (Maybe Val)
runIfKnown e t =
  if S.disjoint (ABTN.freeVars t) (eUnknown e)
    then
      allKnown abss >>= \case
        Nothing -> pure Nothing
        Just vs -> askEnv >>= \env -> liftIO (seRunTerm env (zip fvs (map memOf abss)) t vs)
    else pure Nothing
  where
    fvs = S.toList (ABTN.freeVars t)
    abss = map (look e) fvs

unboxedVal :: Val -> Bool
unboxedVal = \case
  Stack.UnboxedVal _ tag -> case tag of
    Stack.NatTag -> True
    Stack.IntTag -> True
    Stack.CharTag -> True
    Stack.FloatTag -> True
    -- the slot of a wide variable, which only loaded code has
    Stack.WitnessTag _ -> False
  BoxedVal {} -> False

-- | Code the partial evaluator doesn't look into: run if its inputs are
-- all known, otherwise kept as it is, its free variables given values in
-- the output first and its indirect lets numbered anew.
opaque :: (Walk m) => E -> Term -> K -> m Term
opaque e t k =
  runIfKnown e t >>= \case
    Just v -> ret k (Known v Nothing)
    Nothing -> keepOpaque e t k

keepOpaque :: (Walk m) => E -> Term -> K -> m Term
keepOpaque e t k = do
  guardFused k "code kept as it is"
  let fvs = S.toList (ABTN.freeVars t)
  toVars k (map (look e) fvs) \xs -> do
    t' <- renumber (ABTN.renames (M.fromList (zip fvs xs)) t)
    dynResult k BX t'

-- | The indirect lets of a term, numbered anew, so that they can't clash
-- with the output's.
renumber :: (Walk m) => Term -> m Term
renumber = go
  where
    go = \case
      ABTN.TAbs v b -> ABTN.TAbs v <$> go b
      ABTN.TTm (ALet (Indirect _) ms bn bo) -> do
        n <- letNum
        ABTN.TTm <$> (ALet (Indirect n) ms <$> go bn <*> go bo)
      ABTN.TTm f -> ABTN.TTm <$> traverse go f

-- * Clean-up

-- | Residual functions inlined where they are called, when no closure is
-- made of them and they don't call themselves: those that aren't recursive
-- when called once or small, and those recursive through other functions
-- when not too big. That cleans up the partial evaluator's habit of making
-- a residual function at every call under an unknown match.
inlineFns :: S.Set Symbol -> [(Symbol, SuperNormal Reference Symbol)] -> Term -> ([(Symbol, SuperNormal Reference Symbol)], Term)
inlineFns joins fns0 body0 =
  rounds (map fst fns0) infos0 (inlineInfo names0 body0) totals0 (holders inCloses) (holders inHandles)
  where
    names0 = S.fromList (map fst fns0)
    sigs = M.fromList [(f, (ms, ps)) | (f, Lambda ms (ABTN.TAbss ps _)) <- fns0]
    infos0 = M.fromList [(f, inlineInfo names0 bd) | (f, Lambda _ (ABTN.TAbss _ bd)) <- fns0]
    all0 = inlineInfo names0 body0 : M.elems infos0
    totals0 = M.unionsWith (+) (map inCalls all0)
    holders part = M.unionsWith (+) [M.fromSet (const (1 :: Int)) (part i) | i <- all0]
    -- A function is recursive when it is on a cycle of calls. Inlining one
    -- function into its callers leaves every other function on a cycle
    -- exactly when it was on one before: a cycle through the function
    -- inlined goes through its caller now, and no call is added that
    -- wasn't a path. So the cycles are found once.
    recursive =
      S.fromList . concat $
        [ vs
        | Graph.CyclicSCC vs <-
            Graph.stronglyConnComp [(f, f, S.toList (inlineRefs i)) | (f, i) <- M.toList infos0]
        ]
    rounds order infos entry totals closers handlers =
      case find inlinableJoin order <|> find inlinable order of
        Nothing ->
          ( [ (f, Lambda ms (ABTN.TAbss ps (inBody (infos M.! f))))
            | f <- order,
              let (ms, ps) = sigs M.! f
            ],
            inBody entry
          )
        Just f ->
          rounds
            (filter (/= f) order)
            (M.map paste (M.delete f infos))
            (paste entry)
            (M.delete f (M.unionWith (+) totals (M.map (* (calls f - 1)) (inCalls fi))))
            (moved inCloses closers)
            (moved inHandles handlers)
          where
            fi = infos M.! f
            (_, ps) = sigs M.! f
            -- the function's body in place of each of its calls in a
            -- caller, and what is counted of the caller brought up to date
            -- from the counts of the two, without reading the new body
            paste g = case M.lookup f (inCalls g) of
              Nothing -> g
              Just k ->
                Inlining
                  { inBody = inlineCalls f ps (inBody fi) (inBody g),
                    inSize = inSize g + k * (inSize fi - 1),
                    inCalls = M.unionWith (+) (M.delete f (inCalls g)) (M.map (* k) (inCalls fi)),
                    inCloses = inCloses g <> inCloses fi,
                    inHandles = inHandles g <> inHandles fi
                  }
            -- how many bodies make a closure of (or handle the call of)
            -- each function: the callers gain what the function had and
            -- they lacked, and the function's own are gone
            moved part count =
              M.unionWith
                (+)
                count
                ( M.unionsWith
                    (+)
                    ( M.fromSet (const (-1)) (part fi)
                        : [ M.fromSet (const 1) (part fi S.\\ part g)
                          | g <- entry : M.elems (M.delete f infos),
                            M.member f (inCalls g)
                          ]
                    )
                )
      where
        calls f = M.findWithDefault 0 f totals
        closed f = M.findWithDefault 0 f closers > 0
        -- the body of a kept handler stays a call ('handledBody')
        handled f = M.findWithDefault 0 f handlers > 0
        -- a function recursive only through others, if small, goes into its
        -- callers, leaving one that calls itself as the loop (GHC's loop
        -- breaker): fib's two halves become one function, which saves a call
        -- per round
        selfCalls f = S.member f (inlineRefs (infos M.! f))
        -- A join point is shared to keep the code from doubling at every
        -- match, and a call of it costs what a copy doesn't. One with a single
        -- call goes into it. One with more is copied into them if the copies
        -- add little, which bounds what each match adds; of those the
        -- innermost go first, so that one is judged with the join points it
        -- calls already in it: an outer one copied first would double the
        -- calls of the next, and so on down. And join points go
        -- before any other function: a loop's function copied into the join
        -- points it calls gives each of them more calls, and leaves a call
        -- per join point in every round of the loop.
        inlinableJoin f =
          S.member f joins
            && not (closed f || selfCalls f || handled f)
            && ( calls f == 1
                   || S.null (S.delete f (S.intersection joins (inlineRefs i)))
                     && inSize i * (calls f - 1) <= joinCopyLimit
               )
          where
            i = infos M.! f
        inlinable f
          | closed f || selfCalls f || handled f || S.member f joins = False
          | S.member f recursive = inSize (infos M.! f) <= 40
          | otherwise = calls f == 1 || inSize (infos M.! f) <= 4
    -- how many nodes copying a join point into its callers may add
    joinCopyLimit = 100 :: Int

-- | What 'inlineFns' keeps of a body, so that a round reads no body: the
-- body (a function's under its parameters), how many nodes it has, how
-- many times it calls each residual function, and the residual functions
-- it makes closures of and those whose call it handles.
data Inlining = Inlining
  { inBody :: Term,
    inSize :: !Int,
    inCalls :: M.Map Symbol Int,
    inCloses :: S.Set Symbol,
    inHandles :: S.Set Symbol
  }

inlineInfo :: S.Set Symbol -> Term -> Inlining
inlineInfo names bd =
  Inlining
    { inBody = bd,
      inSize = length ns,
      inCalls = M.fromListWith (+) [(g, 1) | AApp (FVar g) _ <- ns, S.member g names],
      inCloses = S.fromList [g | AName (Right g) _ _ <- ns, S.member g names],
      inHandles = S.fromList [g | AHnd _ _ _ (TApp (FVar g) _) <- ns, S.member g names]
    }
  where
    ns = nodes bd

-- | The residual functions a body calls or makes closures of.
inlineRefs :: Inlining -> S.Set Symbol
inlineRefs i = M.keysSet (inCalls i) <> inCloses i

-- | Each call of a residual function, given its parameters and body,
-- replaced by the body with the parameters renamed to the arguments. A
-- part of the term the function isn't free in is left as it is, unread.
-- The copies keep the names their binders had, so a name can be bound more
-- than once after this.
inlineCalls :: Symbol -> [Symbol] -> Term -> Term -> Term
inlineCalls f ps bd = go
  where
    go t
      | S.notMember f (ABTN.freeVars t) = t
      | otherwise = case t of
          TApp (FVar g) xs
            | g == f, length xs == length ps -> ABTN.renames (M.fromList (zip ps xs)) bd
          ABTN.TAbs v b -> ABTN.TAbs v (go b)
          ABTN.TTm x -> ABTN.TTm (fmap go x)

-- | Every node of a term.
nodes :: Term -> [ANormalF Reference Symbol Term]
nodes = \case
  ABTN.TAbs _ b -> nodes b
  ABTN.TTm x -> x : foldMap nodes x

-- | The residual functions a term calls or makes closures of.
refsIn :: S.Set Symbol -> Term -> S.Set Symbol
refsIn names t =
  S.fromList [g | AApp (FVar g) _ <- nodes t, S.member g names]
    <> S.fromList [g | AName (Right g) _ _ <- nodes t, S.member g names]

-- | A let whose body is its variable is what it binds: @x = e; x@ is @e@,
-- which leaves a call as an arm's last act where a placeholder followed it.
returnBound :: Term -> Term
returnBound = \case
  TLets _ [x] _ bn (TVar y) | x == y -> returnBound bn
  ABTN.TAbs v b -> ABTN.TAbs v (returnBound b)
  ABTN.TTm x -> ABTN.TTm (fmap returnBound x)

-- | Variables replaced by terms.
substVars :: M.Map Symbol Term -> Term -> Term
substVars m
  | M.null m = id
  | otherwise = go
  where
    go = \case
      TVar v | Just c <- M.lookup v m -> c
      ABTN.TAbs v b -> ABTN.TAbs v (go b)
      ABTN.TTm x -> ABTN.TTm (fmap go x)

-- | The variables a term binds, with how each is held.
binderMems :: Term -> [(Symbol, Mem)]
binderMems = \case
  ABTN.TAbs _ b -> binderMems b
  ABTN.TTm x -> own x ++ foldMap binderMems x
  where
    own = \case
      ALet _ ms _ bo -> zip (absVars bo) ms
      AName _ _ bo -> boxed bo
      AShift _ bo -> boxed bo
      AMatch _ br -> case br of
        MatchData _ cs _ -> concat [zip (absVars b) ms | (ms, b) <- map snd (EC.mapToList cs)]
        MatchSum cs -> concat [zip (absVars b) ms | (ms, b) <- map snd (EC.mapToList cs)]
        MatchRequest arms df -> concat [zip (absVars b) ms | (_, cs) <- arms, (ms, b) <- map snd (EC.mapToList cs)] ++ boxed df
        MatchRec _ b -> boxed b
        MatchIntegral {} -> []
        MatchNumeric {} -> []
        MatchText {} -> []
        MatchBytes {} -> []
        MatchEmpty -> []
      -- these bind nothing
      ALit _ -> []
      ABLit _ -> []
      AHnd {} -> []
      AApp {} -> []
      AFrc _ -> []
      AVar _ -> []
      ADiscard _ -> []
      ALocal {} -> []
      AUpdate {} -> []
      ABox _ -> []
    boxed b = map (,BX) (absVars b)

absVars :: Term -> [Symbol]
absVars = \case
  ABTN.TAbs v b -> v : absVars b
  _ -> []

-- | The variables each residual function uses from where it is called,
-- which only a join point does ('joined'): the ones free in its body and
-- the ones the functions it calls need, less the ones it binds itself.
-- The globals (the constants) are left to 'constNeeds'.
freeNeeds :: S.Set Symbol -> [(Symbol, SuperNormal Reference Symbol)] -> M.Map Symbol [Symbol]
freeNeeds globals fns = M.map S.toList (fixed direct)
  where
    names = S.fromList (map fst fns)
    direct = M.fromList [(f, ABTN.freeVars t S.\\ (globals <> names)) | (f, Lambda _ t) <- fns]
    bound = M.fromList [(f, S.fromList (absVars t ++ map fst (binderMems t))) | (f, Lambda _ t) <- fns]
    callees = M.fromList [(f, refsIn names t) | (f, Lambda _ t) <- fns]
    fixed m
      | m' == m = m
      | otherwise = fixed m'
      where
        m' =
          M.mapWithKey
            ( \f used ->
                (used <> foldMap (\g -> M.findWithDefault S.empty g m) (M.findWithDefault S.empty f callees))
                  S.\\ M.findWithDefault S.empty f bound
            )
            m

-- | The constants each residual function needs: the ones its body uses and
-- the ones the functions it calls need, in the order of the entry's.
constNeeds :: [Symbol] -> [(Symbol, SuperNormal Reference Symbol)] -> M.Map Symbol [Symbol]
constNeeds consts fns = M.map (\used -> filter (`S.member` used) consts) (fixed direct)
  where
    cset = S.fromList consts
    names = S.fromList (map fst fns)
    direct = M.fromList [(f, S.intersection cset (ABTN.freeVars bd)) | (f, Lambda _ (ABTN.TAbss _ bd)) <- fns]
    callees = M.fromList [(f, refsIn names bd) | (f, Lambda _ (ABTN.TAbss _ bd)) <- fns]
    fixed m
      | m' == m = m
      | otherwise = fixed m'
      where
        m' = M.mapWithKey (\f used -> used <> foldMap (\g -> M.findWithDefault S.empty g m) (M.findWithDefault S.empty f callees)) m

-- | The indirect lets of a lambda numbered 1, 2, ..., unique as the
-- emitter needs them, whatever inlining brought together.
renumberLets :: Term -> Term
renumberLets t = evalState (go t) 1
  where
    go = \case
      ABTN.TAbs v b -> ABTN.TAbs v <$> go b
      ABTN.TTm (ALet (Indirect _) ms bn bo) -> do
        n <- state \n -> (n, n + 1)
        ABTN.TTm <$> (ALet (Indirect n) ms <$> go bn <*> go bo)
      ABTN.TTm x -> ABTN.TTm <$> traverse go x

-- | Each call and closure of a residual function given the constants it
-- needs first ('constNeeds').
threadConsts :: M.Map Symbol [Symbol] -> Term -> Term
threadConsts needs = go
  where
    go = \case
      ABTN.TAbs v b -> ABTN.TAbs v (go b)
      TApp (FVar f) xs | Just cs <- M.lookup f needs -> TApp (FVar f) (cs ++ xs)
      TName x (Right f) xs bo | Just cs <- M.lookup f needs -> TName x (Right f) (cs ++ xs) (go bo)
      ABTN.TTm f -> ABTN.TTm (fmap go f)

-- Instances

-- | The index first: the functions compared are mostly of one group, and
-- equal references are compared hash against hash.
instance Eq Fn where
  Fn r i == Fn r' i' = i == i' && r == r'

-- | Known values are compared by address before they are compared by
-- structure: the runtime's equality has no such shortcut, and nearly every
-- pair of equal known values met here is one value, a table of a program
-- or an interpreter's code, reached twice.
instance Eq KArg where
  a == b = case (a, b) of
    (KKnown v, KKnown w) -> sameBoxed v w || v == w
    (KCon r t xs, KCon r' t' ys) -> r == r' && t == t' && xs == ys
    (KClo f xs, KClo g ys) -> f == g && xs == ys
    (KHole m, KHole n) -> m == n
    (KKont i, KKont j) -> i == j
    _ -> False

instance Ord KArg where
  compare a b = case (a, b) of
    (KKnown v, KKnown w) -> if sameBoxed v w then EQ else compare v w
    (KCon r t xs, KCon r' t' ys) -> compare r r' <> compare t t' <> compare xs ys
    (KClo f xs, KClo g ys) -> compare f g <> compare xs ys
    (KHole m, KHole n) -> compare m n
    (KKont i, KKont j) -> compare i j
    _ -> compare (rank a) (rank b)
    where
      rank :: KArg -> Int
      rank = \case
        KKnown {} -> 0
        KCon {} -> 1
        KClo {} -> 2
        KHole {} -> 3
        KKont {} -> 4

instance Exception GiveUp

instance Exception Redo

instance Exception Escape

instance Exception Reify
