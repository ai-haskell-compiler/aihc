{-# LANGUAGE OverloadedStrings #-}

-- | The labels and the code of the traps.
module Aihc.Native.Lir.Trap
  ( trapLabel,
    trapStubLabel,
    functionTrapTrampolines,
    selectionTraps,
    selectionTrapOrder,
    referenceTrap,
    renderTraps,
  )
where

import Aihc.Native.Lir.Backend (NativeBackend (..), NativeM, ObjectState (..), SelectionState (..), nextLabelId)
import Aihc.Native.Object (Name (..))
import Control.Monad.Trans.State.Strict (get, modify, put)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | The label of the stub that reports one trap message, or of the
-- trampoline of the function to it.
trapLabel :: Text -> NativeM error Name
trapLabel message = do
  state <- get
  let index = trapIndex message state
      order = objectTrapOrder state
  put state {objectTraps = Map.insert message index (objectTraps state), objectTrapOrder = if message `elem` order then order else message : order}
  if objectLocalTraps state
    then case Map.lookup message (objectFunctionTraps state) of
      Just (_, name) -> pure name
      Nothing -> do
        identifier <- nextLabelId
        let name = LocalName identifier (functionTrapLabel (objectFunctionIndex state) index)
        modify (\current -> current {objectFunctionTraps = Map.insert message (index, name) (objectFunctionTraps current)})
        pure name
    else pure (SymbolName (trapStubLabel index))

-- | The number of a trap message. A new message gets the next number.
trapIndex :: Text -> ObjectState -> Int
trapIndex message state = Map.findWithDefault (Map.size (objectTraps state)) message (objectTraps state)

trapStubLabel :: Int -> Text
trapStubLabel index = ".Llir_trap_" <> T.show index

-- | The trampoline of one function to one trap stub.
functionTrapLabel :: Int -> Int -> Text
functionTrapLabel functionIndex index = ".Llir_trap_" <> T.show functionIndex <> "_" <> T.show index

-- | The trampolines of the function being compiled, one for each trap it
-- referenced, and clear them for the next function.
functionTrapTrampolines :: NativeBackend statement register error -> NativeM error [statement]
functionTrapTrampolines backend = do
  state <- get
  put state {objectFunctionTraps = Map.empty}
  pure
    ( case nbTrapTrampoline backend of
        Just render ->
          concat
            [ render name (trapStubLabel index)
            | (_, (index, name)) <- Map.toAscList (objectFunctionTraps state)
            ]
        Nothing -> []
    )

-- | The trap messages of the object so far, with the label of the stub of
-- each message.
selectionTraps :: SelectionState statement -> [(Text, Text)]
selectionTraps state = [(trapStubLabel index, message) | (message, index) <- Map.toList (objectTraps (selectionObject state))]

-- | The trap messages that the last selected function referenced, in the
-- order of the references. A new message gets its number in this order.
selectionTrapOrder :: SelectionState statement -> [Text]
selectionTrapOrder = reverse . objectTrapOrder . selectionObject

-- | The label of the stub of a trap message, which the object writes at its
-- end.
referenceTrap :: Text -> SelectionState statement -> (Text, SelectionState statement)
referenceTrap message state = (trapStubLabel index, state {selectionObject = object {objectTraps = Map.insert message index (objectTraps object)}})
  where
    object = selectionObject state
    index = trapIndex message object

renderTraps :: NativeBackend statement register error -> NativeM error [statement]
renderTraps backend = do
  traps <- Map.toAscList . objectTraps <$> get
  pure (if null traps then [] else nbRenderTraps backend traps)
