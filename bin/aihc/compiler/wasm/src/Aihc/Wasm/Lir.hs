{-# LANGUAGE OverloadedStrings #-}

-- | Compile Lir modules to WebAssembly in the assembly syntax of LLVM MC.
--
-- The narrow integer types, @ptr@, and @code@ are @i32@; a narrow integer is
-- canonical, that is zero-extended. A @code@ value is an index into the
-- function table, so a data field or a literal that names a function is a
-- table-index relocation.
--
-- A Lir value stays on the operand stack when an instruction of its block
-- reads it from the top of the stack. A pure instruction whose only reader
-- is in its block is computed where the reader pushes its operands. Any
-- other value goes into a WebAssembly local. The values that are not live
-- at the same time share a local, and the most used locals get the lowest
-- indices, so that most local instructions encode the index in one byte.
--
-- WebAssembly has structured control flow. A reducible function becomes
-- nested @block@, @loop@, and @if@ constructs, as "Aihc.Wasm.ControlFlow"
-- describes, and a jump assigns the parameters of the target and then
-- continues at the target or branches to the construct that ends at it. An
-- irreducible function is one loop with one nested block per Lir block and
-- a @br_table@ on the current block index.
--
-- Both calling conventions are the WebAssembly convention: the @c@
-- convention of wasm32 maps every Lir type to the same value type. Tail
-- calls are @return_call@.
--
-- @stack.alloc@ reserves memory on the shadow stack below
-- @__stack_pointer@. When each block that uses the memory writes it before
-- it reads it, only those blocks make a frame, and the other paths do not
-- touch @__stack_pointer@. Otherwise the frame lasts for the whole function. A trap calls @aihc_lir_trap@ with the message and its
-- length and then executes @unreachable@; the host runtime provides that
-- function.
--
-- A module has one of two code models, as 'CodeModel' describes. The
-- linker makes an executable from static modules. It makes a shared module
-- from position-independent modules, and a host loads that shared module
-- into an instance that already runs.
module Aihc.Wasm.Lir
  ( WasmLirError (..),
    CodeModel (..),
    compileLirModule,
    compileLirModuleFor,
    writeLirItems,
  )
where

import Aihc.Lir.Inline (prepareCheckedModule, prepareModule)
import Aihc.Lir.Lint qualified as Lint
import Aihc.Lir.Pretty (renderModule)
import Aihc.Lir.Syntax
import Aihc.Wasm.Lir.Function (compileFunction)
import Aihc.Wasm.Lir.Helper (bitScatterHelpers, usesBitScatter, usesFloatMulAdd, usesWideMultiply, wideHelpers)
import Aihc.Wasm.Lir.Module (header, initialModuleState, moduleContext, renderBytes, renderData, renderGlobal)
import Aihc.Wasm.Lir.Monad (CodeModel (..), ModuleState (..), WasmLirError (..), trapMessageSymbol)
import Aihc.Wasm.Lir.Type (wordBytes)
import Control.Exception (finally)
import Control.Monad (unless, when)
import Control.Monad.Trans.State.Strict (runStateT)
import Data.ByteString.Lazy qualified as BL
import Data.Either (fromRight)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as TIO
import System.Directory (removePathForcibly)
import System.IO (Handle, IOMode (WriteMode), withFile)

-- | Compile a module with the static code model.
compileLirModule :: Module -> Either WasmLirError Text
compileLirModule = compileLirModuleFor Static

-- | Lint the module as written and as this backend receives it, then render
-- it. The helpers for wide 64-bit
-- multiplication are Lir functions that the backend adds to the module when
-- it uses them.
compileLirModuleFor :: CodeModel -> Module -> Either WasmLirError Text
compileLirModuleFor model lirModule =
  case prepared of
    Right _ | message : _ <- mapMaybe unsupportedItem userItems -> Left (WasmLirUnsupported message)
    Right _ -> do
      let items = userItems <> [ItemFunction helper | wide, helper <- wideHelpers] <> [ItemFunction helper | scatter, helper <- bitScatterHelpers]
          ctx = moduleContext model items
      (functions, final) <- runStateT (mapM (compileFunction ctx) [function | ItemFunction function <- items]) initialState
      let traps = Map.toAscList (moduleTraps final)
      pure
        ( T.unlines
            ( header ctx items (moduleUsesStack final) (any usesFloatMulAdd [function | ItemFunction function <- items])
                <> concat functions
                <> concatMap (renderData ctx) [dataItem | ItemData dataItem <- items]
                <> concatMap (renderGlobal ctx) [global | ItemGlobal global <- items]
                <> concat
                  [ renderBytes (trapMessageSymbol index) (Text.encodeUtf8 message)
                  | (message, index) <- traps
                  ]
                <> ["\t.no_dead_strip\t__indirect_function_table", ""]
            )
        )
    Left errors -> Left (WasmLirLintErrors errors)
  where
    prepared = prepareCheckedModule wordBytes lirModule
    Module userItems = fromRight (Module []) prepared
    wide = any usesWideMultiply [function | ItemFunction function <- userItems]
    scatter = any usesBitScatter [function | ItemFunction function <- userItems]
    initialState = initialModuleState model

-- | Write the assembly of a module whose items a producer gives one at a
-- time, as 'compileLirModule' renders it. The producer runs two times. The
-- first run keeps only the declarations, because the header and each
-- reference to an internal symbol need them before the first function. The
-- second run writes each function and each data item to a file of its own
-- as it arrives, so the module and its text are never in memory together.
-- The header goes first in the result, and the two files follow it.
--
-- The items are the items that the compiler lowers, so they have no
-- constants and no inline functions. As in the object backends, the items
-- are linted only when @lint@ is set.
writeLirItems :: CodeModel -> Bool -> ((Item -> IO ()) -> IO ()) -> Maybe FilePath -> FilePath -> IO ()
writeLirItems model lint produce dumpPath path =
  writeParts `finally` mapM_ removePathForcibly [functionsPath, dataPath]
  where
    functionsPath = path <> ".functions"
    dataPath = path <> ".data"
    writeParts = writeLirParts model lint produce dumpPath path functionsPath dataPath

writeLirParts :: CodeModel -> Bool -> ((Item -> IO ()) -> IO ()) -> Maybe FilePath -> FilePath -> FilePath -> FilePath -> IO ()
writeLirParts model lint produce dumpPath path functionsPath dataPath = do
  declared <- newIORef []
  produce $ \item ->
    let value = declaration item
     in value `seq` modifyIORef' declared (value :)
  declarations <- reverse <$> readIORef declared
  let ctx = moduleContext model (declarations <> map ItemFunction (wideHelpers <> bitScatterHelpers))
      (symbols, duplicateErrors) = Lint.moduleSymbols (Module [lintDeclaration item | item <- declarations])
  when lint (checkLint duplicateErrors)
  references <- newIORef Set.empty
  progress <- newIORef (initialModuleState model, False, False)
  mulAdd <- newIORef False
  let writeFunction functions function = do
        (state, wide, scatter) <- readIORef progress
        (lines', next) <- either failed pure (runStateT (compileFunction ctx function) state)
        mapM_ (TIO.hPutStrLn functions) lines'
        writeIORef progress (next, wide || usesWideMultiply function, scatter || usesBitScatter function)
        when (usesFloatMulAdd function) (writeIORef mulAdd True)
  withFile functionsPath WriteMode $ \functions ->
    withFile dataPath WriteMode $ \dataHandle ->
      withDump $ \dump -> do
        produce $ \item -> do
          when lint $ do
            checkLint (Lint.lintItem symbols item)
            modifyIORef' references (Set.union (Lint.itemDataReferences item))
          dump item
          case prepareItem item of
            Left message -> failed (WasmLirUnsupported message)
            Right (ItemFunction function) -> writeFunction functions function
            Right (ItemData dataItem) -> mapM_ (TIO.hPutStrLn dataHandle) (renderData ctx dataItem)
            Right _ -> pure ()
        (_, wide, scatter) <- readIORef progress
        mapM_ (writeFunction functions) ([helper | wide, helper <- wideHelpers] <> [helper | scatter, helper <- bitScatterHelpers])
  when lint (readIORef references >>= checkLint . Lint.unreferencedDataErrors (map lintDeclaration declarations))
  (final, wide, scatter) <- readIORef progress
  let headerItems = declarations <> [ItemFunction helper | wide, helper <- wideHelpers] <> [ItemFunction helper | scatter, helper <- bitScatterHelpers]
      traps = Map.toAscList (moduleTraps final)
  withFile path WriteMode $ \output -> do
    usesMulAdd <- readIORef mulAdd
    TIO.hPutStr output (T.unlines (header ctx headerItems (moduleUsesStack final) usesMulAdd))
    copyInto output functionsPath
    copyInto output dataPath
    TIO.hPutStr
      output
      ( T.unlines
          ( concatMap (renderGlobal ctx) [global | ItemGlobal global <- declarations]
              <> concat
                [ renderBytes (trapMessageSymbol index) (Text.encodeUtf8 message)
                | (message, index) <- traps
                ]
              <> ["\t.no_dead_strip\t__indirect_function_table", ""]
          )
      )
  where
    failed :: WasmLirError -> IO value
    failed = ioError . userError . ("Lir backend failed: " <>) . show
    checkLint errors = unless (null errors) (failed (WasmLirLintErrors errors))
    withDump action = case dumpPath of
      Nothing -> action (const (pure ()))
      Just dump -> withFile dump WriteMode $ \handle -> action (TIO.hPutStrLn handle . renderModule . Module . pure)
    -- A declaration keeps what the header and the references read. The
    -- fields are strict, so a declaration in normal form keeps no body.
    declaration item =
      case item of
        ItemFunction function -> ItemFunction function {functionBlocks = []}
        ItemData dataItem -> ItemData dataItem {dataFields = []}
        _ -> item
    lintDeclaration item =
      case item of
        ItemFunction function -> ItemExternFunction (ExternFunction (functionName function) (functionSignature function))
        _ -> item
    prepareItem item =
      case item of
        ItemFunction function | functionLinkage function == Inline -> Left ("inline function " <> unSymbol (functionName function) <> " in a lowered module")
        ItemConstant _ -> Left "constant in a lowered module"
        _ | Just message <- unsupportedItem item -> Left message
        _ -> case prepareModule wordBytes (Module [item]) of
          Module [prepared] -> Right prepared
          _ -> Left "an item that preparation removed or split"

-- | What this backend cannot render in an item. The name of a data item is
-- the address of its first byte, so it cannot have a tag.
unsupportedItem :: Item -> Maybe Text
unsupportedItem item =
  case item of
    ItemData dataItem | dataTag dataItem /= 0 -> Just ("the tag of the data item " <> unSymbol (dataName dataItem))
    _ -> Nothing

copyInto :: Handle -> FilePath -> IO ()
copyInto output source = BL.readFile source >>= BL.hPut output
