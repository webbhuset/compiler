{-# OPTIONS_GHC -fno-warn-x-partial #-}
{-# LANGUAGE OverloadedStrings, QuasiQuotes, TemplateHaskell #-}
module Generate.JavaScript.Expression
  ( generate
  , generateCtor
  , generateTagCtor
  , generateField
  , generateTailDef
  , generateTopLevel
  , generateTopLevelTailDef
  , generateMain
  , Code
  , codeToExpr
  , codeToStmtList
  )
  where


import Prelude hiding (and, or, not, negate, truncate)
import qualified Data.ByteString.Builder as B
import Data.ByteString.Builder.Prim ((>$<), (>*<))
import qualified Data.ByteString.Builder.Prim as P
import qualified Data.Char as Char
import qualified Data.IntMap as IntMap
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Map.Utils as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Data.Utf8 as Utf8

import qualified Crash

import qualified AST.Canonical as Can
import qualified AST.Optimized as Opt
import qualified AST.Prim.Module as Module
import qualified AST.Prim.Name as N
import qualified AST.Utils.Css as Css
import qualified AST.Utils.Shader as Shader
import qualified Generate.Css as CssGen
import qualified Generate.Chunks as Chunks
import qualified Generate.Workers as Workers
import qualified Data.Index as Index
import qualified Elm.Compiler.Type as Type
import qualified Elm.Compiler.Type.Extract as Extract
import qualified Elm.Version as V
import qualified Elm.ModuleName as ModuleName
import qualified Elm.Package as Pkg
import qualified Generate.JavaScript.Builder as JS
import qualified Generate.JavaScript.Name as JsName
import qualified Generate.Mode as Mode
import qualified Json.Encode as Encode
import Json.Encode ((==>))
import qualified Optimize.DecisionTree as DT
import qualified Reporting.Annotation as A



-- EXPRESSIONS


generateJsExpr :: Mode.Mode -> Opt.Expr -> JS.Expr
generateJsExpr mode expression =
  codeToExpr (generate mode expression)


generate :: Mode.Mode -> Opt.Expr -> Code
generate mode expression =
  case expression of
    Opt.Bool b -> JsExpr $ JS.Bool b
    Opt.Chr c ->
      JsExpr $
        case mode of
          Mode.Dev _ _ -> JS.Call toChar [ JS.String (P.primBounded charUtf8 c) ]
          Mode.Prod _ _ -> JS.String (P.primBounded charUtf8 c)

    Opt.Str      s -> JsExpr $ JS.String (Utf8.toBuilder s)
    Opt.Int      i -> JsExpr $ JS.Int i
    Opt.Float    f -> JsExpr $ JS.Float (Utf8.toBuilder f)
    Opt.VarLocal x -> JsExpr $ JS.Ref (JsName.fromLocal x)

    Opt.VarGlobal (Opt.Global h n) ->
      JsExpr $ JS.Ref (JsName.fromGlobal h n)

    Opt.VarEnum (Opt.Global home name) index ->
      case mode of
        Mode.Dev _ _ -> JsExpr $ JS.Ref (JsName.fromGlobal home name)
        Mode.Prod _ _ -> JsExpr $ JS.Int (Index.toMachine index)

    Opt.VarBox (Opt.Global home name) ->
      JsExpr $ JS.Ref $
        case mode of
          Mode.Dev _ _ -> JsName.fromGlobal home name
          Mode.Prod _ _ -> JsName.fromGlobal ModuleName.basics N.identity

    Opt.VarCycle h n     -> JsExpr $ JS.Call (JS.Ref (JsName.fromCycle h n)) []
    Opt.VarDebug n h r u -> JsExpr $ generateDebug n h r u
    Opt.VarKernel  h n   -> JsExpr $ JS.Ref (JsName.fromKernel h n)

    Opt.List entries ->
      case entries of
        [] ->
          JsExpr $ JS.Ref (JsName.fromKernel Module.kernel_list [N.ascii|Nil|])

        _ ->
          JsExpr $
            JS.Call
              (JS.Ref (JsName.fromKernel Module.kernel_list N.fromArray))
              [ JS.Array $ map (generateJsExpr mode) entries
              ]

    Opt.Function args body ->
      generateFunction (map JsName.fromLocal args) (generate mode body)

    Opt.Call f xs     -> JsExpr $ generateCall mode f xs
    Opt.TailCall n xs -> JsBlock $ generateTailCall mode n xs
    Opt.TailBuild n hole cell xs -> JsBlock $ generateTailBuild mode n hole cell xs
    Opt.If bs f       -> generateIf mode bs f

    Opt.Let def body ->
      JsBlock $
        generateDef mode def : codeToStmtList (generate mode body)

    Opt.Destruct (Opt.Destructor name path) body ->
      let
        pathDef = JS.Var (JsName.fromLocal name) (generatePath mode path)
      in
      JsBlock $ pathDef : codeToStmtList (generate mode body)

    Opt.Case label root decider jumps ->
      JsBlock $ generateCase mode label root decider jumps

    Opt.Accessor field ->
      JsExpr $ JS.Function Nothing [JsName.dollar]
        [ JS.Return $
            JS.Access (JS.Ref JsName.dollar) (generateField mode field)
        ]

    Opt.Access record field ->
      JsExpr $ JS.Access (generateJsExpr mode record) (generateField mode field)

    -- A spread copies the record's shape in one step, where the kernel's
    -- `_Utils_update` loop would rebuild it one property at a time.
    Opt.Update record fields ->
      JsExpr $
        JS.ObjectSpread (generateJsExpr mode record) (generateFields mode fields)

    Opt.Record fields ->
      JsExpr $ generateRecord mode fields

    Opt.Unit ->
      case mode of
        Mode.Dev _ _ -> JsExpr $ JS.Ref (JsName.fromKernel Module.kernel_utils [N.ascii|Tuple0|])
        Mode.Prod _ _ -> JsExpr $ JS.Int 0

    Opt.Pair a b ->
      JsExpr $
        JS.Call (JS.Ref (JsName.fromKernel Module.kernel_utils [N.ascii|Tuple2|]))
          [ generateJsExpr mode a
          , generateJsExpr mode b
          ]

    Opt.Triple a b c ->
      JsExpr $
        JS.Call (JS.Ref (JsName.fromKernel Module.kernel_utils [N.ascii|Tuple3|]))
          [ generateJsExpr mode a
          , generateJsExpr mode b
          , generateJsExpr mode c
          ]

    Opt.Shader src attributes uniforms ->
      let
        toTranlation field =
          ( JsName.fromLocal field
          , JS.String (JsName.toBuilder (generateField mode field))
          )

        toTranslationObject fields =
          JS.Object (map toTranlation (Set.toList fields))
      in
      JsExpr $ JS.Object $
        [ ( JsName.fromLocal [N.ascii|src|], JS.String (Shader.toJsStringBuilder src) )
        , ( JsName.fromLocal [N.ascii|attributes|], toTranslationObject attributes )
        , ( JsName.fromLocal [N.ascii|uniforms|], toTranslationObject uniforms )
        ]

    Opt.WorkerRef global ->
      -- placeholder token; replaced with the worker bundle's file name
      -- once all bundles are rendered and hashed (Generate.Workers)
      JsExpr $ JS.String (Workers.tokenBuilder global)

    -- A value from a module imported with `import async`: read it out of
    -- the chunk's exports, which _Chunk_get either has or suspends for.
    Opt.AsyncRef global@(Opt.Global h _) ->
      JsExpr $
        JS.Access
          (JS.Call (JS.Ref Chunks.getName) [ JS.Ref (JsName.fromChunk h) ])
          (Mode.chunkExport mode global)

    Opt.Css home (Css.Content _ (Css.Types classes keyframes vars)) ->
      let
        toClassField field =
          ( generateField mode field
          , JS.String (CssGen.classNameBuilder mode home field)
          )

        toVarField field =
          ( generateField mode field
          , JS.String (CssGen.varNameBuilder mode home field)
          )
      in
      JsExpr $ JS.Object $
        [ ( JsName.fromLocal [N.ascii|classes|]
          , JS.Object (map toClassField (Set.toList classes ++ Set.toList keyframes))
          )
        , ( JsName.fromLocal [N.ascii|vars|]
          , JS.Object (map toVarField (Map.keys vars))
          )
        ]



-- CODE CHUNKS


data Code
  = JsExpr JS.Expr
  | JsBlock [JS.Stmt]


codeToExpr :: Code -> JS.Expr
codeToExpr code =
  case code of
    JsExpr             expr  -> expr
    JsBlock [JS.Return expr] -> expr
    JsBlock stmts            -> JS.Call (JS.Function Nothing [] stmts) []


codeToStmtList :: Code -> [JS.Stmt]
codeToStmtList code =
  case code of
    JsExpr (JS.Call (JS.Function Nothing [] stmts) []) ->
        stmts

    JsExpr expr ->
        [ JS.Return expr ]

    JsBlock stmts ->
        stmts


codeToStmt :: Code -> JS.Stmt
codeToStmt code =
  case code of
    JsExpr (JS.Call (JS.Function Nothing [] stmts) []) ->
        JS.Block stmts

    JsExpr expr ->
        JS.Return expr

    JsBlock [stmt] ->
        stmt

    JsBlock stmts ->
        JS.Block stmts



-- CHARS


{-# NOINLINE toChar #-}
toChar :: JS.Expr
toChar =
  JS.Ref (JsName.fromKernel Module.kernel_utils [N.ascii|chr|])



-- CTOR


generateCtor :: Mode.Mode -> Opt.Global -> Index.ZeroBased -> Int -> Code
generateCtor mode (Opt.Global home name) index arity =
  let
    argNames =
      Index.indexedMap (\i _ -> JsName.fromIndex i) [1 .. arity]
  in
  generateFunctionWith JS.PureCall argNames $ JsExpr $
    ctorObject (ctorTag mode home name index) (map JS.Ref argNames)


ctorTag :: Mode.Mode -> ModuleName.Canonical -> N.Name -> Index.ZeroBased -> JS.Expr
ctorTag mode home name index =
  case mode of
    Mode.Dev _ _  -> JS.String (N.toBuilder name)
    Mode.Prod _ _ -> JS.Int (ctorToInt home name index)


-- The value a constructor or tag builds: its tag under `$`, then one
-- field per argument, named a, b, c, ...
ctorObject :: JS.Expr -> [JS.Expr] -> JS.Expr
ctorObject tag values =
  JS.Object $
    (JsName.dollar, tag) : Index.indexedMap (\i value -> (JsName.fromIndex i, value)) values


ctorToInt :: ModuleName.Canonical -> N.Name -> Index.ZeroBased -> Int
ctorToInt home name index =
  if home == ModuleName.dict && (name == rbNode || name == rbEmpty) then
    0 - Index.toHuman index
  else
    Index.toMachine index


{-# NOINLINE rbNode  #-}; rbNode  :: N.Name; rbNode  = [N.ascii|RBNode_elm_builtin|]
{-# NOINLINE rbEmpty #-}; rbEmpty :: N.Name; rbEmpty = [N.ascii|RBEmpty_elm_builtin|]



-- STRUCTURAL VARIANT TAGS


-- Structural variant tags are identified at runtime by a fully qualified
-- string, so that same-named tags declared in different modules can coexist
-- in one union. The string is the same in dev and prod modes.
--
generateTagCtor :: Opt.Global -> Int -> Code
generateTagCtor (Opt.Global home name) arity =
  let
    argNames =
      Index.indexedMap (\i _ -> JsName.fromIndex i) [1 .. arity]
  in
  generateFunctionWith JS.PureCall argNames $ JsExpr $
    ctorObject (JS.String (tagNameToBuilder home name)) (map JS.Ref argNames)


tagNameToBuilder :: ModuleName.Canonical -> N.Name -> B.Builder
tagNameToBuilder (ModuleName.Canonical pkg home) name =
  B.stringUtf8 (Pkg.toChars pkg)
    <> B.char7 ':'
    <> Module.toBuilder home
    <> B.char7 '.'
    <> N.toBuilder name



-- RECORDS


generateRecord :: Mode.Mode -> Map.Map N.Name Opt.Expr -> JS.Expr
generateRecord mode fields =
  JS.Object (generateFields mode fields)


generateFields :: Mode.Mode -> Map.Map N.Name Opt.Expr -> [(JsName.Name, JS.Expr)]
generateFields mode fields =
  let
    toPair (field, value) =
      (generateField mode field, generateJsExpr mode value)
  in
  map toPair (Map.toList fields)


generateField :: Mode.Mode -> N.Name -> JsName.Name
generateField mode name =
  case mode of
    Mode.Dev _ _           -> JsName.fromLocal name
    Mode.Prod _ shortNames -> $(Map.require 'generateField) name (Mode._fields shortNames) N.toChars




-- DEBUG


generateDebug :: N.Name -> ModuleName.Canonical -> A.Region -> Maybe N.Name -> JS.Expr
generateDebug name (ModuleName.Canonical _ home) region unhandledValueName =
  if name /= N.todo then
    JS.Ref (JsName.fromGlobal ModuleName.debug name)
  else
    case unhandledValueName of
      Nothing ->
        JS.Call (JS.Ref (JsName.fromKernel Module.kernel_debug N.todo)) $
          [ JS.String (Module.toBuilder home)
          , regionToJsExpr region
          ]

      Just valueName ->
        JS.Call (JS.Ref (JsName.fromKernel Module.kernel_debug [N.ascii|todoCase|])) $
          [ JS.String (Module.toBuilder home)
          , regionToJsExpr region
          , JS.Ref (JsName.fromLocal valueName)
          ]


regionToJsExpr :: A.Region -> JS.Expr
regionToJsExpr (A.Region start end) =
  JS.Object
    [ [N.ascii|start|] ===> JS.Object [ [N.ascii|line|] ===> JS.Int sr, [N.ascii|column|] ===> JS.Int sc ]
    , [N.ascii|end|]   ===> JS.Object [ [N.ascii|line|] ===> JS.Int er, [N.ascii|column|] ===> JS.Int ec ]
    ]
  where
    (===>) n v = (JsName.fromLocal n, v)
    (sr, sc) = A.toEditorRowCol start
    (er, ec) = A.toEditorRowCol end



-- FUNCTION


generateFunction :: [JsName.Name] -> Code -> Code
generateFunction =
  generateFunctionWith JS.Call


-- With JS.PureCall, the F2..F9 wrapper is marked as a call a minifier may
-- drop when nothing uses its result; see generateTopLevelFunction.
generateFunctionWith :: (JS.Expr -> [JS.Expr] -> JS.Expr) -> [JsName.Name] -> Code -> Code
generateFunctionWith call args body =
  case IntMap.lookup (length args) funcHelpers of
    Just helper ->
      JsExpr $
        call helper
          [ JS.Function Nothing args $
              codeToStmtList body
          ]

    Nothing ->
      let
        addArg arg code =
          JsExpr $ JS.Function Nothing [arg] $
            codeToStmtList code
      in
      foldr addArg body args


{-# NOINLINE funcHelpers #-}
funcHelpers :: IntMap.IntMap JS.Expr
funcHelpers =
  IntMap.fromList $
    map (\n -> (n, JS.Ref (JsName.makeF n))) [2..9]



-- TOP-LEVEL DEFINITIONS
--
-- A top-level function that would be wrapped in F2..F9 is emitted as two
-- definitions: the bare function under its direct name, then the wrapped
-- one under the global's own name, so that a saturated call can skip the
-- A2..A9 dispatch (see Mode.Callees). Everything else is one `var`.
--
-- These are separate statements rather than one `var a = .., b = ..;`:
-- the chunk scanner (Generate.JavaScript.Scope) only counts a definition
-- that starts its own line.
--
-- The wrapper is often unused, when every call goes to the bare function.
-- Its F2..F9 call is marked `/* @__PURE__ */` so that a minifier can drop
-- it then: F2 is declared inside the bundle, so flags like esbuild's
-- `--pure:F2`, which only apply to global names, can't.


generateTopLevel :: Mode.Mode -> Opt.Global -> Opt.Expr -> [JS.Stmt]
generateTopLevel mode global@(Opt.Global home name) expr =
  case expr of
    Opt.Function args body | hasDirectName (length args) ->
      generateTopLevelFunction global (map JsName.fromLocal args) (generate mode body)

    _ ->
      [ JS.Var (JsName.fromGlobal home name) (generateJsExpr mode expr) ]


generateTopLevelTailDef :: Mode.Mode -> Opt.Global -> [N.Name] -> Opt.Expr -> [JS.Stmt]
generateTopLevelTailDef mode global@(Opt.Global home name) argNames body =
  if hasDirectName (length argNames) then
    generateTopLevelFunction global (map JsName.fromLocal argNames) (generateTailBody mode name body)
  else
    [ JS.Var (JsName.fromGlobal home name) (codeToExpr (generateTailDef mode name argNames body)) ]


generateTopLevelFunction :: Opt.Global -> [JsName.Name] -> Code -> [JS.Stmt]
generateTopLevelFunction (Opt.Global home name) args body =
  let
    direct = JsName.fromDirect home name
  in
  [ JS.Var direct (JS.Function Nothing args (codeToStmtList body))
  , JS.Var (JsName.fromGlobal home name) (JS.PureCall (funcHelpers IntMap.! length args) [JS.Ref direct])
  ]


-- Whether a function of this many parameters gets a direct name of its
-- own. One parameter needs none, since the function is already bare, and
-- ten or more have no F helper.
hasDirectName :: Int -> Bool
hasDirectName arity =
  IntMap.member arity funcHelpers



-- CALLS


generateCall :: Mode.Mode -> Opt.Expr -> [Opt.Expr] -> JS.Expr
generateCall mode func args =
  case func of
    Opt.VarGlobal global@(Opt.Global (ModuleName.Canonical pkg _) _) | pkg == Pkg.core ->
      generateCoreCall mode global args

    Opt.VarBox _ ->
      case mode of
        Mode.Dev _ _ -> generateCallHelp mode func args
        Mode.Prod _ _ ->
          case args of
            [arg] -> generateJsExpr mode arg
            _     -> generateCallHelp mode func args

    Opt.VarGlobal (Opt.Global home name) ->
      generateGlobalCall mode home name (map (generateJsExpr mode) args)

    _ ->
      generateCallHelp mode func args


generateCallHelp :: Mode.Mode -> Opt.Expr -> [Opt.Expr] -> JS.Expr
generateCallHelp mode func args =
  generateNormalCall
    (generateJsExpr mode func)
    (map (generateJsExpr mode) args)


-- A call to a global whose definition is known (see Mode.Callees) goes
-- straight to the bare function when it has enough arguments; any extra
-- ones are applied to the result. For a kernel function, and for a global
-- whose value is an F2..F9 wrapper (an Html element function), the bare
-- function is the `f` the wrapper keeps. A saturated constructor
-- application is the object itself. Anything else goes through A2..A9.
generateGlobalCall :: Mode.Mode -> ModuleName.Canonical -> N.Name -> [JS.Expr] -> JS.Expr
generateGlobalCall mode home name args =
  case Mode.callee mode (Opt.Global home name) of
    Just (Mode.Function (Opt.Global fnHome fnName) arity) | length args >= arity ->
      let
        direct =
          if arity == 1 then JsName.fromGlobal fnHome fnName else JsName.fromDirect fnHome fnName
      in
      callBare (JS.Ref direct) arity args

    Just (Mode.Kernel kernelHome kernelName arity) | length args >= arity ->
      callBare (wrappedFunction (JS.Ref (JsName.fromKernel kernelHome kernelName))) arity args

    Just (Mode.Wrapper (Opt.Global wrapperHome wrapperName) arity) | length args >= arity ->
      callBare (wrappedFunction (JS.Ref (JsName.fromGlobal wrapperHome wrapperName))) arity args

    Just (Mode.Ctor (Opt.Global ctorHome ctorName) index arity) | length args == arity ->
      ctorObject (ctorTag mode ctorHome ctorName index) args

    Just (Mode.Tag (Opt.Global tagHome tagName) arity) | length args == arity ->
      ctorObject (JS.String (tagNameToBuilder tagHome tagName)) args

    _ ->
      generateNormalCall (JS.Ref (JsName.fromGlobal home name)) args


-- Calls a bare function of this arity with the first arguments, and
-- applies any others to its result.
callBare :: JS.Expr -> Int -> [JS.Expr] -> JS.Expr
callBare bare arity args =
  let
    (now, later) = splitAt arity args
  in
  generateNormalCall (JS.Call bare now) later


-- The bare function an F2..F9 wrapper keeps in its `f` property.
wrappedFunction :: JS.Expr -> JS.Expr
wrappedFunction wrapper =
  JS.Access wrapper (JsName.fromLocal [N.ascii|f|])


generateNormalCall :: JS.Expr -> [JS.Expr] -> JS.Expr
generateNormalCall func args =
  case IntMap.lookup (length args) callHelpers of
    Just helper -> JS.Call helper (func:args)
    Nothing     -> List.foldl' (\f a -> JS.Call f [a]) func args


{-# NOINLINE callHelpers #-}
callHelpers :: IntMap.IntMap JS.Expr
callHelpers =
  IntMap.fromList $
    map (\n -> (n, JS.Ref (JsName.makeA n))) [2..9]



-- CORE CALLS


generateCoreCall :: Mode.Mode -> Opt.Global -> [Opt.Expr] -> JS.Expr
generateCoreCall mode (Opt.Global home@(ModuleName.Canonical _ h) name) args
  | h == Module.basics  = generateBasicsCall mode home name args
  | h == Module.bitwise = generateBitwiseCall mode home name (map (generateJsExpr mode) args)
  | h == Module.tuple   = generateTupleCall   mode home name (map (generateJsExpr mode) args)
  | h == Module.jsArray = generateJsArrayCall mode home name (map (generateJsExpr mode) args)
  | h == Module.list    = generateListCall    mode home name (map (generateJsExpr mode) args)
  | otherwise           = generateGlobalCall  mode home name (map (generateJsExpr mode) args)


-- `List.cons` is an alias of a kernel function, so its arity is not in the
-- graph, but it is the function behind `::` and worth a direct call.
generateListCall :: Mode.Mode -> ModuleName.Canonical -> N.Name -> [JS.Expr] -> JS.Expr
generateListCall mode home name args =
  case args of
    [first, rest] | name == [N.ascii|cons|] ->
      JS.Call (JS.Ref (JsName.fromKernel Module.kernel_list [N.ascii|Cons|])) [first, rest]

    _ ->
      generateGlobalCall mode home name args


generateTupleCall :: Mode.Mode -> ModuleName.Canonical -> N.Name -> [JS.Expr] -> JS.Expr
generateTupleCall mode home name args =
  case args of
    [value]
      | name == N.first  -> JS.Access value (JsName.fromLocal N.a)
      | name == N.second -> JS.Access value (JsName.fromLocal N.b)
      | otherwise        -> generateGlobalCall mode home name args

    _ ->
      generateGlobalCall mode home name args


generateJsArrayCall :: Mode.Mode -> ModuleName.Canonical -> N.Name -> [JS.Expr] -> JS.Expr
generateJsArrayCall mode home name args =
  case args of
    [entry]        | name == [N.ascii|singleton|] -> JS.Array [entry]
    [index, array] | name == [N.ascii|unsafeGet|] -> JS.Index array index
    _                                             -> generateGlobalCall mode home name args


generateBitwiseCall :: Mode.Mode -> ModuleName.Canonical -> N.Name -> [JS.Expr] -> JS.Expr
generateBitwiseCall mode h n args =
  case args of
    [arg]
      | n == complement -> JS.Prefix JS.PrefixComplement arg
      | otherwise       -> generateGlobalCall mode h n args

    [left,right]
      | n == and            -> JS.Infix JS.OpBitwiseAnd left right
      | n == or             -> JS.Infix JS.OpBitwiseOr  left right
      | n == xor            -> JS.Infix JS.OpBitwiseXor left right
      | n == shiftLeftBy    -> JS.Infix JS.OpLShift     right left
      | n == shiftRightBy   -> JS.Infix JS.OpSpRShift   right left
      | n == shiftRightZfBy -> JS.Infix JS.OpZfRShift   right left
      | otherwise           -> generateGlobalCall mode h n args

    _ ->
      generateGlobalCall mode h n args


{-# NOINLINE complement     #-}; complement     :: N.Name; complement     = [N.ascii|complement|]
{-# NOINLINE shiftLeftBy    #-}; shiftLeftBy    :: N.Name; shiftLeftBy    = [N.ascii|shiftLeftBy|]
{-# NOINLINE shiftRightBy   #-}; shiftRightBy   :: N.Name; shiftRightBy   = [N.ascii|shiftRightBy|]
{-# NOINLINE shiftRightZfBy #-}; shiftRightZfBy :: N.Name; shiftRightZfBy = [N.ascii|shiftRightZfBy|]


generateBasicsCall :: Mode.Mode -> ModuleName.Canonical -> N.Name -> [Opt.Expr] -> JS.Expr
generateBasicsCall mode h n args =
  case args of
    [elmArg] ->
      case generateJsExpr mode elmArg of
        arg
          | n == not      -> JS.Prefix JS.PrefixNot arg
          | n == negate   -> JS.Prefix JS.PrefixNegate arg
          | n == toFloat  -> arg
          | n == truncate -> JS.Infix JS.OpBitwiseOr arg (JS.Int 0)
          | otherwise     -> generateGlobalCall mode h n [arg]

    [elmLeft, elmRight]
      -- NOTE: removed "composeL" and "composeR" because of this issue:
      -- https://github.com/elm/compiler/issues/1722
      | n == append -> genAppend mode elmLeft elmRight
      | n == apL    -> generateJsExpr mode $ apply elmLeft elmRight
      | n == apR    -> generateJsExpr mode $ apply elmRight elmLeft
      | otherwise   ->
          let
            left  = generateJsExpr mode elmLeft
            right = generateJsExpr mode elmRight
          in
          case () of
            ()
              | n == add         -> JS.Infix JS.OpAdd left right
              | n == sub         -> JS.Infix JS.OpSub left right
              | n == mul         -> JS.Infix JS.OpMul left right
              | n == fdiv        -> JS.Infix JS.OpDiv left right
              | n == idiv        -> JS.Infix JS.OpBitwiseOr (JS.Infix JS.OpDiv left right) (JS.Int 0)
              | n == eq          -> equal left right
              | n == neq         -> notEqual left right
              | n == lt          -> comp JS.OpLt JS.OpLt   0  left right
              | n == gt          -> comp JS.OpGt JS.OpGt   0  left right
              | n == le          -> comp JS.OpLe JS.OpLt   1  left right
              | n == ge          -> comp JS.OpGe JS.OpGt (-1) left right
              | n == or          -> JS.Infix JS.OpOr  left right
              | n == and         -> JS.Infix JS.OpAnd left right
              | n == xor         -> JS.Infix JS.OpNe  left right
              | n == remainderBy -> JS.Infix JS.OpMod right left
              | otherwise        -> generateGlobalCall mode h n [left, right]

    _ ->
      generateGlobalCall mode h n (map (generateJsExpr mode) args)


{-# NOINLINE not         #-}; not         :: N.Name; not         = [N.ascii|not|]
{-# NOINLINE negate      #-}; negate      :: N.Name; negate      = [N.ascii|negate|]
{-# NOINLINE toFloat     #-}; toFloat     :: N.Name; toFloat     = [N.ascii|toFloat|]
{-# NOINLINE truncate    #-}; truncate    :: N.Name; truncate    = [N.ascii|truncate|]
{-# NOINLINE append      #-}; append      :: N.Name; append      = [N.ascii|append|]
{-# NOINLINE apL         #-}; apL         :: N.Name; apL         = [N.ascii|apL|]
{-# NOINLINE apR         #-}; apR         :: N.Name; apR         = [N.ascii|apR|]
{-# NOINLINE add         #-}; add         :: N.Name; add         = [N.ascii|add|]
{-# NOINLINE sub         #-}; sub         :: N.Name; sub         = [N.ascii|sub|]
{-# NOINLINE mul         #-}; mul         :: N.Name; mul         = [N.ascii|mul|]
{-# NOINLINE fdiv        #-}; fdiv        :: N.Name; fdiv        = [N.ascii|fdiv|]
{-# NOINLINE idiv        #-}; idiv        :: N.Name; idiv        = [N.ascii|idiv|]
{-# NOINLINE eq          #-}; eq          :: N.Name; eq          = [N.ascii|eq|]
{-# NOINLINE neq         #-}; neq         :: N.Name; neq         = [N.ascii|neq|]
{-# NOINLINE lt          #-}; lt          :: N.Name; lt          = [N.ascii|lt|]
{-# NOINLINE gt          #-}; gt          :: N.Name; gt          = [N.ascii|gt|]
{-# NOINLINE le          #-}; le          :: N.Name; le          = [N.ascii|le|]
{-# NOINLINE ge          #-}; ge          :: N.Name; ge          = [N.ascii|ge|]
{-# NOINLINE or          #-}; or          :: N.Name; or          = [N.ascii|or|]
{-# NOINLINE and         #-}; and         :: N.Name; and         = [N.ascii|and|]
{-# NOINLINE xor         #-}; xor         :: N.Name; xor         = [N.ascii|xor|]
{-# NOINLINE remainderBy #-}; remainderBy :: N.Name; remainderBy = [N.ascii|remainderBy|]

{-# NOINLINE cmp      #-}; cmp      :: N.Name; cmp      = [N.ascii|cmp|]
{-# NOINLINE ap       #-}; ap       :: N.Name; ap       = [N.ascii|ap|]
{-# NOINLINE valueOf  #-}; valueOf  :: N.Name; valueOf  = [N.ascii|valueOf|]


equal :: JS.Expr -> JS.Expr -> JS.Expr
equal left right =
  if isLiteral left || isLiteral right then
    strictEq left right
  else
    JS.Call (JS.Ref (JsName.fromKernel Module.kernel_utils eq)) [left, right]


notEqual :: JS.Expr -> JS.Expr -> JS.Expr
notEqual left right =
  if isLiteral left || isLiteral right then
    strictNEq left right
  else
    JS.Prefix JS.PrefixNot $
      JS.Call (JS.Ref (JsName.fromKernel Module.kernel_utils eq)) [left, right]


comp :: JS.InfixOp -> JS.InfixOp -> Int -> JS.Expr -> JS.Expr -> JS.Expr
comp idealOp backupOp backupInt left right =
  if isLiteral left || isLiteral right then
    JS.Infix idealOp left right
  else
    JS.Infix backupOp
      (JS.Call (JS.Ref (JsName.fromKernel Module.kernel_utils cmp)) [left, right])
      (JS.Int backupInt)




isLiteral :: JS.Expr -> Bool
isLiteral expr =
  case expr of
    JS.String _ -> True
    JS.Float  _ -> True
    JS.Int    _ -> True
    JS.Bool   _ -> True
    _           -> False


apply :: Opt.Expr -> Opt.Expr -> Opt.Expr
apply func value =
  case func of
    Opt.Accessor field -> Opt.Access value field
    Opt.Call f args    -> Opt.Call f (args ++ [value])
    _                  -> Opt.Call func [value]


genAppend :: Mode.Mode -> Opt.Expr -> Opt.Expr -> JS.Expr
genAppend mode left right =
  if any isStringLiteral seqs
    then foldr1 (JS.Infix JS.OpAdd) seqs
    else foldr1 utils_ap seqs
  where
    seqs =
      generateJsExpr mode left : toSeqs mode right

    utils_ap a b =
      JS.Call (JS.Ref (JsName.fromKernel Module.kernel_utils ap)) [a, b]


toSeqs :: Mode.Mode -> Opt.Expr -> [JS.Expr]
toSeqs mode expr =
  case expr of
    Opt.Call (Opt.VarGlobal (Opt.Global h n)) [left, right]
      | h == ModuleName.basics && n == append ->
          generateJsExpr mode left : toSeqs mode right

    _ ->
      [generateJsExpr mode expr]


isStringLiteral :: JS.Expr -> Bool
isStringLiteral expr =
  case expr of
    JS.String _ -> True
    _           -> False



-- SIMPLIFY INFIX OPERATORS


strictEq :: JS.Expr -> JS.Expr -> JS.Expr
strictEq left right =
  case left of
    JS.Int  0 -> JS.Prefix JS.PrefixNot right
    JS.Bool b -> if b then right else JS.Prefix JS.PrefixNot right
    _ ->
      case right of
        JS.Int  0 -> JS.Prefix JS.PrefixNot left
        JS.Bool b -> if b then left else JS.Prefix JS.PrefixNot left
        _         -> JS.Infix JS.OpEq left right


strictNEq :: JS.Expr -> JS.Expr -> JS.Expr
strictNEq left right =
  case left of
    JS.Int  0 -> JS.Prefix JS.PrefixNot (JS.Prefix JS.PrefixNot right)
    JS.Bool b -> if b then JS.Prefix JS.PrefixNot right else right
    _ ->
      case right of
        JS.Int  0 -> JS.Prefix JS.PrefixNot (JS.Prefix JS.PrefixNot left)
        JS.Bool b -> if b then JS.Prefix JS.PrefixNot left else left
        _         -> JS.Infix JS.OpNe left right



-- TAIL CALL


-- TODO check if JS minifiers collapse unnecessary temporary variables
--
generateTailCall :: Mode.Mode -> N.Name -> [(N.Name, Opt.Expr)] -> [JS.Stmt]
generateTailCall mode name args =
  let
    toTempVars (argName, arg) =
      ( JsName.makeTemp argName, generateJsExpr mode arg )

    toRealVars (argName, _) =
      JS.ExprStmt $
        JS.Assign (JS.LRef (JsName.fromLocal argName)) (JS.Ref (JsName.makeTemp argName))
  in
  JS.Vars (map toTempVars args)
  : map toRealVars args
  ++ [ JS.Continue (Just (JsName.fromLocal name)) ]



-- DEFINITIONS


generateDef :: Mode.Mode -> Opt.Def -> JS.Stmt
generateDef mode def =
  case def of
    Opt.Def name body ->
      JS.Var (JsName.fromLocal name) (generateJsExpr mode body)

    Opt.TailDef name argNames body ->
      JS.Var (JsName.fromLocal name) (codeToExpr (generateTailDef mode name argNames body))


generateTailDef :: Mode.Mode -> N.Name -> [N.Name] -> Opt.Expr -> Code
generateTailDef mode name argNames body =
  generateFunction (map JsName.fromLocal argNames) (generateTailBody mode name body)


-- A function with a tail call modulo cons (see Optimize.Expression) builds
-- its result front to back: `$start` is a sentinel whose hole field will
-- hold the result, `$end` the cell appended last. Each iteration appends
-- a cell (generateTailBuild), and every return of the body becomes
-- filling the last cell's hole and returning what hangs off the sentinel.
generateTailBody :: Mode.Mode -> N.Name -> Opt.Expr -> Code
generateTailBody mode name body =
  let
    loop stmt =
      JS.Labelled (JsName.fromLocal name) (JS.While (JS.Bool True) stmt)
  in
  case findHole body of
    Nothing ->
      JsBlock [ loop (codeToStmt (generate mode body)) ]

    Just hole ->
      let
        field = JsName.fromIndex hole
      in
      JsBlock
        [ JS.Var JsName.tailStart (JS.Object [ (field, JS.Null) ])
        , JS.Var JsName.tailEnd (JS.Ref JsName.tailStart)
        , loop (fillHole field (codeToStmt (generate mode body)))
        ]


generateTailBuild :: Mode.Mode -> N.Name -> Index.ZeroBased -> Opt.Expr -> [(N.Name, Opt.Expr)] -> [JS.Stmt]
generateTailBuild mode name hole cell args =
  JS.Var JsName.tailCell (generateJsExpr mode cell)
  : JS.ExprStmt (JS.Assign (JS.LDot (JS.Ref JsName.tailEnd) (JsName.fromIndex hole)) (JS.Ref JsName.tailCell))
  : JS.ExprStmt (JS.Assign (JS.LRef JsName.tailEnd) (JS.Ref JsName.tailCell))
  : generateTailCall mode name args


-- Rewrites every return of the loop body. Nested functions are expressions,
-- so their own returns are never reached.
fillHole :: JsName.Name -> JS.Stmt -> JS.Stmt
fillHole field stmt =
  case stmt of
    JS.Return expr ->
      JS.Block
        [ JS.ExprStmt (JS.Assign (JS.LDot (JS.Ref JsName.tailEnd) field) expr)
        , JS.Return (JS.Access (JS.Ref JsName.tailStart) field)
        ]

    JS.Block stmts ->
      JS.Block (map (fillHole field) stmts)

    JS.IfStmt condition thenStmt elseStmt ->
      JS.IfStmt condition (fillHole field thenStmt) (fillHole field elseStmt)

    JS.Switch expr clauses ->
      JS.Switch expr (map fillClause clauses)

    JS.While condition body ->
      JS.While condition (fillHole field body)

    JS.Labelled label body ->
      JS.Labelled label (fillHole field body)

    JS.Try body name handler ->
      JS.Try (fillHole field body) name (fillHole field handler)

    JS.EmptyStmt -> stmt
    JS.ExprStmt _ -> stmt
    JS.Break _ -> stmt
    JS.Continue _ -> stmt
    JS.Throw _ -> stmt
    JS.Var _ _ -> stmt
    JS.Vars _ -> stmt
    JS.FunctionStmt _ _ _ -> stmt
  where
    fillClause clause =
      case clause of
        JS.Case expr stmts -> JS.Case expr (map (fillHole field) stmts)
        JS.Default stmts   -> JS.Default (map (fillHole field) stmts)


-- The hole of a tail-recursive-modulo-cons body, from any of its sites;
-- the optimizer only produces them when they all agree.
findHole :: Opt.Expr -> Maybe Index.ZeroBased
findHole expression =
  case expression of
    Opt.TailBuild _ hole _ _ ->
      Just hole

    Opt.If branches finally ->
      firstHole (findHole finally : map (findHole . snd) branches)

    Opt.Let _ body ->
      findHole body

    Opt.Destruct _ body ->
      findHole body

    Opt.Case _ _ decider jumps ->
      firstHole (deciderHole decider : map (findHole . snd) jumps)

    _ ->
      Nothing


deciderHole :: Opt.Decider Opt.Choice -> Maybe Index.ZeroBased
deciderHole decider =
  case decider of
    Opt.Leaf (Opt.Inline expr) -> findHole expr
    Opt.Leaf (Opt.Jump _)      -> Nothing
    Opt.Chain _ success failure -> firstHole [ deciderHole success, deciderHole failure ]
    Opt.FanOut _ tests fallback -> firstHole (deciderHole fallback : map (deciderHole . snd) tests)


firstHole :: [Maybe Index.ZeroBased] -> Maybe Index.ZeroBased
firstHole =
  Maybe.listToMaybe . Maybe.catMaybes



-- PATHS


generatePath :: Mode.Mode -> Opt.Path -> JS.Expr
generatePath mode path =
  case path of
    Opt.Root  n   -> JS.Ref (JsName.fromLocal n)
    Opt.Index i p -> JS.Access (generatePath mode p) (JsName.fromIndex i)
    Opt.Field f p -> JS.Access (generatePath mode p) (generateField mode f)
    Opt.Unbox p ->
      case mode of
        Mode.Dev _ _ -> JS.Access (generatePath mode p) (JsName.fromIndex Index.first)
        Mode.Prod _ _ -> generatePath mode p



-- GENERATE IFS


generateIf :: Mode.Mode -> [(Opt.Expr, Opt.Expr)] -> Opt.Expr -> Code
generateIf mode givenBranches givenFinal =
  let
    (branches, final) =
      crushIfs givenBranches givenFinal

    convertBranch (condition, expr) =
      ( generateJsExpr mode condition
      , generate mode expr
      )

    branchExprs = map convertBranch branches
    finalCode = generate mode final
  in
  if isBlock finalCode || any (isBlock . snd) branchExprs then
    JsBlock [ foldr addStmtIf (codeToStmt finalCode) branchExprs ]
  else
    JsExpr $ foldr addExprIf (codeToExpr finalCode) branchExprs


addExprIf :: (JS.Expr, Code) -> JS.Expr -> JS.Expr
addExprIf (condition, branch) final =
  JS.If condition (codeToExpr branch) final


addStmtIf :: (JS.Expr, Code) -> JS.Stmt -> JS.Stmt
addStmtIf (condition, branch) final =
  JS.IfStmt condition (codeToStmt branch) final


isBlock :: Code -> Bool
isBlock code =
  case code of
    JsBlock _ -> True
    JsExpr  _ -> False


crushIfs :: [(Opt.Expr, Opt.Expr)] -> Opt.Expr -> ([(Opt.Expr, Opt.Expr)], Opt.Expr)
crushIfs branches final =
  crushIfsHelp [] branches final


crushIfsHelp
    :: [(Opt.Expr, Opt.Expr)]
    -> [(Opt.Expr, Opt.Expr)]
    -> Opt.Expr
    -> ([(Opt.Expr, Opt.Expr)], Opt.Expr)
crushIfsHelp visitedBranches unvisitedBranches final =
  case unvisitedBranches of
    [] ->
        case final of
          Opt.If subBranches subFinal ->
              crushIfsHelp visitedBranches subBranches subFinal

          _ ->
              (reverse visitedBranches, final)

    visiting : unvisited ->
        crushIfsHelp (visiting : visitedBranches) unvisited final



-- CASE EXPRESSIONS


generateCase :: Mode.Mode -> N.Name -> N.Name -> Opt.Decider Opt.Choice -> [(Int, Opt.Expr)] -> [JS.Stmt]
generateCase mode label root decider jumps =
  foldr (goto mode label) (generateDecider mode label root decider) jumps


goto :: Mode.Mode -> N.Name -> (Int, Opt.Expr) -> [JS.Stmt] -> [JS.Stmt]
goto mode label (index, branch) stmts =
  let
    labeledDeciderStmt =
      JS.Labelled
        (JsName.makeLabel label index)
        (JS.While (JS.Bool True) (JS.Block stmts))
  in
  labeledDeciderStmt : codeToStmtList (generate mode branch)


generateDecider :: Mode.Mode -> N.Name -> N.Name -> Opt.Decider Opt.Choice -> [JS.Stmt]
generateDecider mode label root decisionTree =
  case decisionTree of
    Opt.Leaf (Opt.Inline branch) ->
      codeToStmtList (generate mode branch)

    Opt.Leaf (Opt.Jump index) ->
      [ JS.Break (Just (JsName.makeLabel label index)) ]

    Opt.Chain testChain success failure ->
      [ JS.IfStmt
          (List.foldl1' (JS.Infix JS.OpAnd) (map (generateIfTest mode root) testChain))
          (JS.Block $ generateDecider mode label root success)
          (JS.Block $ generateDecider mode label root failure)
      ]

    Opt.FanOut path edges fallback ->
      [ JS.Switch
          (generateCaseTest mode root path (fst (head edges)))
          ( foldr
              (\edge cases -> generateCaseBranch mode label root edge : cases)
              [ JS.Default (generateDecider mode label root fallback) ]
              edges
          )
      ]


generateIfTest :: Mode.Mode -> N.Name -> (DT.Path, DT.Test) -> JS.Expr
generateIfTest mode root (path, test) =
  let
    value = pathToJsExpr mode root path
  in
  case test of
    DT.IsCtor home name index _ opts ->
      let
        tag =
          case mode of
            Mode.Dev _ _ -> JS.Access value JsName.dollar
            Mode.Prod _ _ ->
              case opts of
                Can.Normal -> JS.Access value JsName.dollar
                Can.Enum   -> value
                Can.Unbox  -> value
      in
      strictEq tag $
        case mode of
          Mode.Dev _ _ -> JS.String (N.toBuilder name)
          Mode.Prod _ _ -> JS.Int (ctorToInt home name index)

    DT.IsTag home name ->
      strictEq
        (JS.Access value JsName.dollar)
        (JS.String (tagNameToBuilder home name))

    DT.IsBool True  -> value
    DT.IsBool False -> JS.Prefix JS.PrefixNot value
    DT.IsInt i      -> strictEq value (JS.Int i)

    DT.IsChr char ->
      strictEq (JS.String (P.primBounded charUtf8 char)) $
        case mode of
          Mode.Dev _ _ -> JS.Call (JS.Access value (JsName.fromLocal valueOf)) []
          Mode.Prod _ _ -> value

    DT.IsStr string ->
      strictEq value (JS.String (Utf8.toBuilder string))

    DT.IsCons ->
      JS.Access value (JsName.fromLocal N.b)

    DT.IsNil ->
      JS.Prefix JS.PrefixNot $
        JS.Access value (JsName.fromLocal N.b)

    DT.IsTuple ->
      $(Crash.crash 'generateIfTest) "COMPILER BUG - there should never be tests on a tuple"



generateCaseBranch :: Mode.Mode -> N.Name -> N.Name -> (DT.Test, Opt.Decider Opt.Choice) -> JS.Case
generateCaseBranch mode label root (test, subTree) =
  JS.Case
    (generateCaseValue mode test)
    (generateDecider mode label root subTree)


generateCaseValue :: Mode.Mode -> DT.Test -> JS.Expr
generateCaseValue mode test =
  case test of
    DT.IsCtor home name index _ _ ->
      case mode of
        Mode.Dev _ _ -> JS.String (N.toBuilder name)
        Mode.Prod _ _ -> JS.Int (ctorToInt home name index)

    DT.IsTag home name ->
      JS.String (tagNameToBuilder home name)

    DT.IsInt  i -> JS.Int i
    DT.IsChr  c -> JS.String (P.primBounded charUtf8 c)
    DT.IsStr  s -> JS.String (Utf8.toBuilder s)
    DT.IsBool _ -> $(Crash.crash 'generateCaseValue) "COMPILER BUG - there should never be three tests on a boolean"
    DT.IsCons   -> $(Crash.crash 'generateCaseValue) "COMPILER BUG - there should never be three tests on a list"
    DT.IsNil    -> $(Crash.crash 'generateCaseValue) "COMPILER BUG - there should never be three tests on a list"
    DT.IsTuple  -> $(Crash.crash 'generateCaseValue) "COMPILER BUG - there should never be three tests on a tuple"


generateCaseTest :: Mode.Mode -> N.Name -> DT.Path -> DT.Test -> JS.Expr
generateCaseTest mode root path exampleTest =
  let
    value = pathToJsExpr mode root path
  in
  case exampleTest of
    DT.IsCtor _ _ _ _ opts ->
      case mode of
        Mode.Dev _ _ -> JS.Access value JsName.dollar
        Mode.Prod _ _ ->
          case opts of
            Can.Normal -> JS.Access value JsName.dollar
            Can.Enum   -> value
            Can.Unbox  -> value

    DT.IsTag _ _ ->
      JS.Access value JsName.dollar

    DT.IsInt _ -> value
    DT.IsStr _ -> value
    DT.IsChr _ ->
      case mode of
        Mode.Dev _ _ -> JS.Call (JS.Access value (JsName.fromLocal valueOf)) []
        Mode.Prod _ _ -> value

    DT.IsBool _ -> $(Crash.crash 'generateCaseTest) "COMPILER BUG - there should never be three tests on a list"
    DT.IsCons   -> $(Crash.crash 'generateCaseTest) "COMPILER BUG - there should never be three tests on a list"
    DT.IsNil    -> $(Crash.crash 'generateCaseTest) "COMPILER BUG - there should never be three tests on a list"
    DT.IsTuple  -> $(Crash.crash 'generateCaseTest) "COMPILER BUG - there should never be three tests on a list"



-- PATTERN PATHS


pathToJsExpr :: Mode.Mode -> N.Name -> DT.Path -> JS.Expr
pathToJsExpr mode root path =
  case path of
    DT.Index i p ->
      JS.Access (pathToJsExpr mode root p) (JsName.fromIndex i)

    DT.Unbox p ->
      case mode of
        Mode.Dev _ _ -> JS.Access (pathToJsExpr mode root p) (JsName.fromIndex Index.first)
        Mode.Prod _ _ -> pathToJsExpr mode root p

    DT.Empty ->
      JS.Ref (JsName.fromLocal root)



-- GENERATE CHAR


charUtf8 :: P.BoundedPrim Char
charUtf8 =
    P.condB (== '\\') (esc 0x5C) $
    P.condB (== '\'') (esc 0x27) $
    P.condB (>= ' ' ) P.charUtf8 $
    P.condB (== '\b') (esc 0x62) $
    P.condB (== '\f') (esc 0x66) $
    P.condB (== '\n') (esc 0x6E) $
    P.condB (== '\r') (esc 0x72) $
    P.condB (== '\t') (esc 0x74) $ fallback
  where
    {-# INLINE esc #-}
    esc w =
      P.liftFixedToBounded $ const (0x5C,w) >$< P.word8 >*< P.word8

    {-# INLINE fallback #-}
    fallback =
      P.liftFixedToBounded $ (\c -> (0x5C,(0x75,(0x30,(0x30,toFallback c))))) >$<
        P.word8 >*< P.word8 >*< P.word8 >*< P.word8 >*< P.word8 >*< P.word8

    toFallback char =
        if w < 0x10
        then (0x30, if w < 0x0a then w + 0x30 else w + 0x57)
        else (0x31, if w < 0x1a then w + 0x20 else w + 0x47)
      where
        w = fromIntegral (Char.ord char)



-- GENERATE MAIN


generateMain :: Mode.Mode -> ModuleName.Canonical -> Opt.Main -> JS.Expr
generateMain mode home main =
  case main of
    Opt.Static ->
      JS.Ref (JsName.fromKernel Module.kernel_vdom [N.ascii|init|])
        # JS.Ref (JsName.fromGlobal home N.main)
        # JS.Int 0
        # JS.Int 0

    Opt.Dynamic msgType decoder ->
      JS.Ref (JsName.fromGlobal home N.main)
        # generateJsExpr mode decoder
        # toDebugMetadata mode msgType

    -- scripts are started by _System_run, not through an exported init
    Opt.Script ->
      JS.Ref (JsName.fromGlobal home N.main)

    -- a worker root is generated by generateWorkerBundle and never exported
    Opt.Worker ->
      JS.Ref (JsName.fromGlobal home N.main)


(#) :: JS.Expr -> JS.Expr -> JS.Expr
(#) func arg =
  JS.Call func [arg]


toDebugMetadata :: Mode.Mode -> Can.Type -> JS.Expr
toDebugMetadata mode msgType =
  case mode of
    Mode.Prod _ _ ->
      JS.Int 0

    Mode.Dev _ Nothing ->
      JS.Int 0

    Mode.Dev _ (Just interfaces) ->
      JS.Json $ Encode.object $
        [ "versions" ==> Encode.object [ "elm" ==> V.encode V.compiler ]
        , "types"    ==> Type.encodeMetadata (Extract.fromMsg interfaces msgType)
        ]
