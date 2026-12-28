{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns #-}

-- | Fuzz tests for the generational collector.
--
-- No source fixture can drive this test. The collector's input is a heap
-- state together with the stacks of the threads, and a compiled program
-- reaches only the states its own evaluation produces. The test therefore
-- builds random heaps and stacks directly through the runtime interface. A
-- C driver plays the part of compiled code for several threads, and a model
-- in this module predicts what every collection must keep.
--
-- The model knows no collector policy. After every collection it checks
-- that each object and frame it reaches from the roots survived with the
-- same content, that the ages of the survivors grew, and that the scheduler
-- state matches. Only a full collection, which marks from scratch, must
-- keep the reachable set and nothing else. At the end of a gen2 cycle, the
-- gen2 objects that were dead at its snapshot must be gone. The runtime
-- verifier, built into the test runtime under @AIHC_GC_VERIFY@, checks the
-- internal invariants of the collector at the same points.
--
-- A script is a list of epochs. Each epoch reserves nursery space, allocates
-- one block of objects, then runs operations on the heap, the stacks, and
-- the threads, and then collects. The generator threads the model through
-- every choice, so a shrink of an early command regenerates the commands
-- after it against the shrunk state and every shrunk script stays valid.
module Test.Native.GcFuzz
  ( tests,
    withGcFuzzProperty,
  )
where

import Aihc.Native (NativeTarget (Llvm), backendCompiler)
import Aihc.Testing.RuntimeArchive (RuntimeBuild (..), cachedRuntimeArchive)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, finally, fromException, onException, throwIO, try)
import Control.Monad (forM, replicateM, unless)
import Data.Bits (shiftL, (.|.))
import Data.Char (isSpace)
import Data.Either (fromRight)
import Data.Functor ((<&>))
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Word (Word64)
import Hedgehog (Gen, Property, annotate, classify, evalIO, failure, forAllWith, property, withTests)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric (readHex, showHex)
import System.Directory (doesFileExist, getCurrentDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hGetContents, hGetLine, hPutStr, hSetBuffering)
import System.IO.Error (tryIOError)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (CreateProcess (std_err, std_in, std_out), ProcessHandle, StdStream (CreatePipe), createProcess, proc, readProcessWithExitCode, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

-- * Tests

-- | Give each batch its own driver and release it when the batch stops.
withGcFuzzProperty :: (Property -> IO a) -> IO a
withGcFuzzProperty action =
  bracket compileDriver (removeDirectoryRecursive . fst) $ \build ->
    bracket (newDriver (pure build)) stopDriver $ \driver ->
      action (prop_collect (pure driver))

tests :: TestTree
tests =
  withResource compileDriver (removeDirectoryRecursive . fst) $ \getBuild ->
    withResource (newDriver getBuild) stopDriver $ \getDriver ->
      testGroup
        "generational collector fuzz"
        [ testProperty "collects random heaps and stacks" (prop_collect getDriver),
          testCase "forwards the target of an evaluated static thunk" (checkScript getDriver evaluatedStaticScript),
          testCase "scans the frames below a pop across chunks" (checkScript getDriver deepPopScript),
          testCase "keeps a thunk a waiter of another thread names" (checkScript getDriver waiterScript),
          testCase "keeps a thread that a thunk update wakes in a cycle" (checkScript getDriver wokenWaiterScript),
          testCase "scans the frames of a kept thread whose MVar dies" (checkScript getDriver deadMVarScript),
          testCase "keeps what a stale static thunk names at a cycle snapshot" (checkScript getDriver staleStaticSnapshotScript),
          testCase "keeps what a stale static thunk names at a second cycle" (checkScript getDriver staleStaticSecondCycleScript),
          testCase "keeps what a stale static thunk names through a queued finalizer" (checkScript getDriver staleStaticFinalizerScript),
          testCase "keeps the MVar of a blocked thread that a claimed thunk keeps" (checkScript getDriver claimedOwnerMVarScript),
          testCase "keeps what a young waiter names at a cycle snapshot" (checkScript getDriver youngWaiterSnapshotScript),
          testCase "drops a freed object from the remembered set of another capability" (checkScript getDriver remotePurgeScript),
          testCase "promotes a global object that names a young thunk without a collection" (checkScript getDriver globalPromotionScript),
          testCase "grows the nursery after a local collection beside a young large array" (checkScript getDriver localGrowthScript),
          testCase "updates a gen2 referrer of a bridge survivor in a later local collection" (checkScript getDriver bridgeSurvivorScript),
          testCase "promotes what an old object of a full gen1 names" (checkScript getDriver oldPromotionScript),
          testCase "promotes the gen1 value of a weak object when its new key escapes" (checkScript getDriver escapedKeyScript),
          testCase "keeps the MVar of a blocked thread in its local heap with its weak object" (checkScript getDriver waitedKeyScript),
          testCase "names the original of an exception that a raise promoted by a copy" (checkScript getDriver raisedOriginalScript),
          testCase "keeps what a frame names when a pop passes the frame in a cycle" (checkScript getDriver passedFrameScript),
          testCase "promotes gen1 at a bridge collection with several capabilities" (checkScript getDriver bridgeGen1Script),
          testCase "copies a young thunk into the value of a global thunk without a collection" (checkScript getDriver globalUpdateScript),
          testCase "updates a claimed thunk with an exception that names a passed evaluation" (checkScript getDriver passedRaiseScript),
          testCase "drops the stable name of a thunk that raised when its raise closure dies" (checkScript getDriver deadRaiseStableScript),
          testCase "scans the frames below a raise that collects" (checkScript getDriver raiseCollectionFramesScript),
          testCase "promotes a thunk that a raise updated" (checkScript getDriver raisedPromotionScript),
          testCase "skips the table of an evaluated thunk when the value of a static thunk dies" (checkScript getDriver evaluatedTableScript),
          testCase "makes a waiter evaluate a thunk result that is not a value" (checkScript getDriver evaluatedResultScript),
          testCase "updates a thunk during the claim of another worker in a cycle" (checkScript getDriver claimingUpdateScript),
          testCase "blocks on a thunk during the claim of another worker" (checkScript getDriver claimingBlockScript)
        ]

-- | The initial thread updates thunk 2 of gen2 during a gen2 cycle, while
-- another worker is between the two stores of a claim of thunk 2. The
-- frames of 200 words keep the cycle active. Field zero of the thunk is
-- null, so the barrier of the update must not read it. The update must wait
-- for the end of the claim.
claimingUpdateScript :: [Command]
claimingUpdateScript =
  [ CMachine 0 1 512 64,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 8,
    CNew 2 KThunk [] Nothing,
    CRoot 0 (VHeap 2),
    CCollectGeneration 2,
    CCollectGeneration 2
  ]
    <> [CPush fid (FSNormal (replicate 200 False) Nothing (replicate 200 (VWord 0))) | fid <- [10 .. 12]]
    <> [ CCycle,
         CPush 13 (FSUpdate 2),
         CClaiming 2 initialThread,
         CEnter 13 (Just (VStatic 12)),
         CCollect
       ]

-- | The initial thread claims thunk 2, and thread 5 blocks on it while the
-- claim is between its two stores. Thread 5 must wait for the end of the
-- claim, and it then becomes a waiter of the initial thread.
claimingBlockScript :: [Command]
claimingBlockScript =
  [ CMachine 0 0 512 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 32,
    CNew 2 KThunk [] Nothing,
    CNew 4 KClosure [] Nothing,
    CPush 2 (FSUpdate 2),
    CPush 3 (FSNormal [] Nothing []),
    CFork 5 5 (VHeap 4),
    CYield,
    CPush 6 (FSNormal [] Nothing []),
    CClaiming 2 initialThread,
    CBlock 2,
    CCollect
  ]

-- | Thread 5 waits for thunk 2, and the initial thread updates thunk 2
-- with static thunk 0. Static thunk 0 is not a value, so the waiter must
-- evaluate it before it continues. The collection keeps static thunk 0 for
-- that evaluation. Then the waiter runs, and the evaluation goes through
-- static thunk 0 to node 3.
evaluatedResultScript :: [Command]
evaluatedResultScript =
  [ CMachine 0 0 512 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 32,
    CNew 2 KThunk [] Nothing,
    CNew 3 KNode [] Nothing,
    CNew 4 KClosure [] Nothing,
    CSUpdate 0 (VHeap 3),
    CPush 2 (FSUpdate 2),
    CPush 3 (FSNormal [] Nothing []),
    CFork 5 5 (VHeap 4),
    CYield,
    CPush 6 (FSNormal [] Nothing []),
    CBlock 2,
    CEnter 2 (Just (VStatic 0)),
    CCollect,
    CYield,
    CCollect
  ]

-- | Thunk 4 has a table that names static thunk 7, and static thunk 7
-- gets thunk 7 as its value. A bridge collection moves thunk 4 into gen2,
-- and then the update frame evaluates thunk 4. Thus no live code names the
-- table, and the gen2 cycle frees the value of static thunk 7. The code
-- of an evaluated thunk is dead, so the verifier must not follow its
-- table to the stale value.
evaluatedTableScript :: [Command]
evaluatedTableScript =
  [CMachine 7 0 128 0, CCapabilities 3, CSrt 0 [7] [], CSrt 1 [] []]
    <> [CSSrt slot Nothing | slot <- [0 .. 11]]
    <> [CCurrentSrt Nothing, CPush 1 FSStop, CFill 0, CReserve 0, CCollect, CFill 8, CReserve 8]
    <> [ CNew 2 KNode [] Nothing,
         CNew 3 KNode [] Nothing,
         CNew 4 KThunk [] (Just 0),
         CNew 5 KNode [] Nothing,
         CNew 6 KNode [] Nothing,
         CNew 7 KThunk [] Nothing
       ]
    <> [CGlobal index (VHeap 4) | index <- [0 .. 3]]
    <> [CGlobal 6 (VHeap 7), CPush 2 (FSForward [] Nothing []), CCurrentSrt Nothing]
    <> replicate 7 (CSSet 8 0 VNull)
    <> [CSUpdate 7 (VHeap 7), CPush 3 (FSUpdate 4), CSUpdate 0 (VHeap 4), CSUpdate 1 (VStatic 0), CCollect]
    <> [CFill 1, CReserve 7, CNew 8 KNode [] Nothing]
    <> [CGlobal index (VHeap 8) | index <- [0, 1, 2, 4, 5, 6]]
    <> [CSSet 8 0 VNull, CSUpdate 2 (VHeap 8), CSUpdate 3 (VStatic 0), CSUpdate 4 (VStatic 0)]
    <> [CEnter 3 (Just (VStatic 0)), CCycle]

-- | A yield claims thunk 3, and then the thread raises with a full
-- nursery. The raise updates the claimed thunk, and the update collects.
-- Compiled code gives no frame root at a raise. The collection must still
-- scan the update frame and the catch frame below it: the update frame
-- names thunk 3, which the collection moves, and only the catch frame
-- names the young handler.
raiseCollectionFramesScript :: [Command]
raiseCollectionFramesScript =
  [ CMachine 0 2 128 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 24,
    CNew 2 KClosure [] Nothing,
    CNew 3 KThunk [] Nothing,
    CNew 5 KNode [] Nothing,
    CRoot 0 (VHeap 3),
    CRoot 1 (VHeap 5),
    CPush 2 (FSCatch Nothing (VHeap 2)),
    CPush 3 (FSUpdate 3),
    CPush 4 (FSNormal [False] Nothing [VWord 0]),
    CYield,
    CFill 0,
    CRaise (VHeap 5),
    CCollect
  ]

-- | A yield claims thunk 3, and a raise updates it with a raise closure.
-- The closure is a young thunk, and the promotion of thunk 3 reaches it
-- through the indirection. A young thunk stops a copy, so the promotion
-- collects. The model does not know the age of a raise closure, and it
-- must accept the collection.
raisedPromotionScript :: [Command]
raisedPromotionScript =
  [ CMachine 1 1 128 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 16,
    CNew 2 KClosure [] Nothing,
    CNew 3 KThunk [] Nothing,
    CNew 4 KNode [] Nothing,
    CRoot 0 (VHeap 3),
    CPush 2 (FSCatch Nothing (VHeap 2)),
    CPush 3 (FSUpdate 3),
    CPush 4 (FSNormal [False] Nothing [VWord 0]),
    CYield,
    CRaise (VHeap 4),
    CPromote 3 0,
    CCollect
  ]

-- | Evaluate a static thunk into a heap object that only the thunk keeps
-- alive, then force a collection. The thunk must reach the moved object
-- afterwards.
--
-- This fixed script is a unit test for the same reason as the property: no
-- source fixture can force a collection at a chosen heap state, so the
-- script drives the runtime directly.
evaluatedStaticScript :: [Command]
evaluatedStaticScript =
  [ CMachine 0 0 64 0,
    CSrt 0 [0] [],
    CCurrentSrt (Just 0),
    CPush 1 FSStop,
    CReserve 2,
    CNew 2 KNode [] Nothing,
    CSUpdate 0 (VHeap 2),
    CFill 0,
    CCollect
  ]

-- | A global object names a young thunk. A promotion goes through young
-- objects only, so a promotion of the global object does not reach the
-- thunk and does not collect.
globalPromotionScript :: [Command]
globalPromotionScript =
  [ CMachine 1 0 64 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 2,
    CNew 2 KNode [True] Nothing,
    CPromote 2 0,
    CCollect,
    CReserve 2,
    CNew 3 KThunk [] Nothing,
    CSet 2 0 (VHeap 3),
    CPromote 2 0,
    CCollect
  ]

-- | The second capability allocates a large array, and its nursery stays
-- empty. A reservation of the first capability does not fit its nursery,
-- so it collects its local heap and grows the nursery. No other nursery
-- holds objects, so no bridge collection runs, and the array stays young.
localGrowthScript :: [Command]
localGrowthScript =
  -- The driver adds the thread record to the space, and the nursery
  -- rounds the sum up to 256 bytes, which the reservation exceeds.
  [ CMachine 0 1 112 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CHeap 1,
    CArray 2 4094 Nothing,
    CHeap 0,
    CRoot 0 (VHeap 2),
    CReserve 33
  ]

-- | A root and a frame of the first capability name objects of the second
-- capability. A bridge collection reaches object 2 from the root first and
-- object 3, which names object 2, from the frame. A frame of a bridge
-- collection moves its referents into gen2, so object 3 goes into gen2. The
-- next local collection of the second capability copies its gen1 and must
-- update the field of object 3.
bridgeSurvivorScript :: [Command]
bridgeSurvivorScript =
  [ CMachine 0 1 512 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CHeap 1,
    CReserve 4,
    CNew 2 KNode [] Nothing,
    CNew 3 KNode [True] Nothing,
    CSet 3 0 (VHeap 2),
    CRoot 0 (VHeap 2),
    CHeap 0,
    CPush 4 (FSNormal [True] Nothing [VHeap 3]),
    CCollectGeneration 2,
    CHeap 1,
    CGen2Limit 0,
    CFill 0,
    CReserve 1
  ]

-- | A local collection moves object 2 into gen1. Then object 2 becomes the
-- value of a local weak object with the new key 3. A store into a global
-- moves the key into gen2, and the weak object goes with it. Thus the escape
-- collection must copy gen1 too, although the key does not name object 2.
escapedKeyScript :: [Command]
escapedKeyScript =
  [ CMachine 1 1 512 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 1,
    CNew 2 KNode [] Nothing,
    CRoot 0 (VHeap 2),
    CFill 0,
    CReserve (3 + 7),
    CArray 3 1 Nothing,
    CLiveWeak 3 2 2,
    CPromote 3 0,
    CCollect
  ]

-- | The first thread waits on the young MVar 4, which is the key of a local
-- weak object. The thread record is in gen2. A local collection must keep
-- the MVar local: a scan of the record moved it into gen2 without its weak
-- object.
waitedKeyScript :: [Command]
waitedKeyScript =
  [ CMachine 0 1 512 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 32,
    CNew 2 KClosure [] Nothing,
    CMVar 4,
    CLiveWeak 4 2 2,
    CRoot 0 (VHeap 2),
    CFork 5 2 (VHeap 2),
    CTake 4,
    CFill 0,
    CReserve 1
  ]

-- | The static thunk moves the claimed thunk 2 into gen2. The raise updates
-- thunk 2 and promotes the exception 3 by a copy. The original of the
-- exception does not change, so the driver can still name it. Its stable
-- name must be the name of the copy.
raisedOriginalScript :: [Command]
raisedOriginalScript =
  [ CMachine 0 1 512 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CPush 2 (FSCatch Nothing (VStatic 0)),
    CReserve 32,
    CNew 2 KThunk [] Nothing,
    CPush 3 (FSUpdate 2),
    CSUpdate 1 (VHeap 2),
    CReserve 32,
    CNew 3 KNode [] Nothing,
    CRoot 0 (VHeap 3),
    CRaise (VHeap 3),
    CStable (VHeap 3),
    CCollect
  ]

-- | Object 2 is in gen1 before the last collection, and objects 3 and 4 are
-- new. Gen1 is at its upper limit, so the collection moves the old object 2
-- into gen2. Object 2 names object 3, so object 3 must go into gen2 too. But
-- a root names object 3 directly, and object 4 names object 2. If the
-- collection visited the roots first, object 3 would be in gen1 before
-- object 2 goes into gen2.
oldPromotionScript :: [Command]
oldPromotionScript =
  [ CMachine 0 2 512 0,
    CCapabilities 2,
    CGen1Limit 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 2,
    CNew 2 KNode [True] Nothing,
    CRoot 0 (VHeap 2),
    CFill 0,
    CReserve 3,
    CNew 3 KNode [] Nothing,
    CNew 4 KNode [True] Nothing,
    CSet 2 0 (VHeap 3),
    CSet 4 0 (VHeap 2),
    CRoot 0 (VHeap 3),
    CRoot 1 (VHeap 4),
    CFill 0,
    CReserve 1
  ]

-- | The update of static thunk 0 promotes a copy of object 2, and the root
-- keeps the original. Forward frame 8 names the static thunk. The frames
-- above it fill its chunk and start a new chunk, so the snapshot of the
-- cycle defers the frames of the lower chunk. The entry of frame 8
-- continues into frame 2 and passes frame 8 without a read. The cycle must
-- keep the copy that the static thunk names, because the snapshot reached
-- it.
passedFrameScript :: [Command]
passedFrameScript =
  [ CMachine 0 2 128 64,
    CCapabilities 2,
    CPush 1 FSStop,
    CReserve 1,
    CNew 2 KNode [] Nothing,
    CRoot 1 (VHeap 2),
    CSUpdate 0 (VHeap 2),
    CPush 2 (FSNormal [] Nothing []),
    CPush 8 (FSForward [True] Nothing [VStatic 0])
  ]
    <> [CPush fid (FSNormal (replicate 200 False) Nothing (replicate 200 (VWord 0))) | fid <- [10 .. 12]]
    <> [CCycle, CEnter 8 Nothing, CCollect]

-- | Object 2 is in the gen1 of the first capability, and object 3 in its
-- nursery names object 2. A reservation of the second capability empties
-- every nursery in a bridge collection, which promotes object 3 into gen2.
-- The stable name of object 2 then collects the first capability. A gen2
-- object must not name the gen1 object, because that collection does not
-- update the gen2 object.
bridgeGen1Script :: [Command]
bridgeGen1Script =
  [ CMachine 0 1 128 0,
    CCapabilities 2,
    CPush 1 FSStop,
    CReserve 5,
    CNew 2 KNode [] Nothing,
    CRoot 0 (VHeap 2),
    CReserve 56,
    CNew 3 KNode [True] Nothing,
    CSet 3 0 (VHeap 2),
    CRoot 0 (VHeap 3),
    CHeap 1,
    CReserve 57,
    CStable (VHeap 2)
  ]

-- | Thunk 2 is in gen2, and the update of thunk 2 gives the young thunk 3.
-- No update frame names thunk 3, so the update copies thunk 3 into gen2
-- and does not collect.
globalUpdateScript :: [Command]
globalUpdateScript =
  [ CMachine 0 1 128 0,
    CCapabilities 2,
    CPush 1 FSStop,
    CReserve 2,
    CNew 2 KThunk [] Nothing,
    CRoot 0 (VHeap 2),
    CCollect,
    CCollect,
    CPush 3 (FSUpdate 2),
    CReserve 2,
    CNew 3 KThunk [] Nothing,
    CEnter 3 (Just (VHeap 3)),
    CCollect
  ]

-- | Two collections claim thunk 2 and move it into gen2. The evaluation of
-- thunk 2 then evaluates the young thunk 3, which raises itself, as
-- @let e = throw e@ does. The raise first passes the update frame of thunk
-- 3, so that evaluation has ended. It then updates thunk 2 with an
-- exception that names thunk 3, and this store copies thunk 3 into gen2.
passedRaiseScript :: [Command]
passedRaiseScript =
  [ CMachine 0 2 128 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 4,
    CNew 2 KThunk [] Nothing,
    CNew 4 KClosure [] Nothing,
    CRoot 0 (VHeap 2),
    CPush 2 (FSCatch Nothing (VHeap 4)),
    CPush 3 (FSUpdate 2),
    CCollect,
    CCollect,
    CReserve 8,
    CNew 3 KThunk [] Nothing,
    CRoot 1 (VHeap 3),
    CPush 4 (FSUpdate 3),
    CRaise (VHeap 3),
    CCollect
  ]

-- | A collection claims thunk 2, and a raise then makes the thunk an
-- indirection to a raise closure. A stable name names the thunk, and the
-- name resolves to the raise closure. Nothing else reaches the thunk at
-- the full collection, so the collection must clear the name.
deadRaiseStableScript :: [Command]
deadRaiseStableScript =
  [ CMachine 0 1 128 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 8,
    CNew 2 KThunk [] Nothing,
    CRoot 0 (VHeap 2),
    CPush 2 (FSCatch Nothing (VHeap 2)),
    CPush 3 (FSUpdate 2),
    CStable (VHeap 2),
    CCollect,
    CReserve 8,
    CRaise (VHeap 2),
    CRoot 0 VNull,
    CCollectGeneration 2
  ]

-- | The second capability stores into a gen2 object, which then dies. A
-- gen2 cycle that starts and ends in a local collection of the first
-- capability frees the object. The next local collection of the second
-- capability must not scan it from its remembered set.
remotePurgeScript :: [Command]
remotePurgeScript =
  [ CMachine 0 1 512 0,
    CCapabilities 2,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 2,
    CNew 2 KNode [True] Nothing,
    CRoot 0 (VHeap 2),
    CCollectGeneration 2,
    CCollectGeneration 2,
    CHeap 1,
    CSet 2 0 (VStatic 0),
    CHeap 0,
    CRoot 0 VNull,
    CGen2Limit 0,
    CFill 0,
    CReserve 1,
    CFill 0,
    CReserve 1,
    CHeap 1,
    CFill 0,
    CReserve 1,
    CHeap 0
  ]

-- | A stack of frames across several chunks, a gen2 cycle with a small
-- slice, and a pop into a lower chunk followed by new frames. The frames
-- below the pop keep their referents.
deepPopScript :: [Command]
deepPopScript =
  [CMachine 0 0 512 64, CCurrentSrt Nothing, CPush 1 FSStop, CReserve 8, CNew 2 KNode [True] Nothing, CNew 3 KNode [True] Nothing]
    <> [CPush fid (FSNormal (replicate 200 False) Nothing (replicate 200 (VWord 7))) | fid <- [2 .. 9]]
    <> [CPush 10 (FSNormal [True] Nothing [VHeap 2]), CPush 11 (FSNormal [True] Nothing [VHeap 3])]
    <> [CCycle, CEnter 11 Nothing, CEnter 10 Nothing, CEnter 9 Nothing]
    <> [CPush fid (FSNormal (replicate 200 False) Nothing (replicate 200 (VWord 9))) | fid <- [12 .. 14]]
    <> [CReserve 2, CNew 4 KNode [True] Nothing, CSet 4 0 (VHeap 2), CCollect, CCollectGeneration 1, CCollect, CCollectGeneration 2]

-- | A thread blocks on a thunk another thread evaluates. The waiter keeps
-- the continuation frame of the blocked thread, and the update wakes it.
waiterScript :: [Command]
waiterScript =
  [ CMachine 0 0 512 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 32,
    CNew 2 KThunk [True] Nothing,
    CNew 3 KNode [] Nothing,
    CNew 4 KClosure [] Nothing,
    CPush 2 (FSNormal [True] Nothing [VHeap 3]),
    CPush 3 (FSUpdate 2),
    CPush 4 (FSNormal [] Nothing []),
    CFork 5 5 (VHeap 4),
    CYield,
    CPush 6 (FSNormal [True] Nothing [VHeap 2]),
    CBlock 2,
    CCollect,
    CEnter 3 (Just (VHeap 3)),
    CCollectGeneration 1,
    CYield,
    CCollect
  ]

-- | A thread waits for a thunk that the initial thread evaluates. A gen2
-- cycle takes its snapshot, and only the waiter of the thunk names the
-- thread. Then the update of the thunk wakes the thread before the marker
-- scans the waiter. The wake deletes the thread from the waiter and puts
-- it on the run queue, which the cycle does not scan again. Thus the wake
-- must shade the thread. If it does not, the end of the cycle frees a
-- thread record that the run queue names.
--
-- A slice of one word keeps the waiter unscanned until the update. The
-- last collections give the cycle the slices that it needs to end.
wokenWaiterScript :: [Command]
wokenWaiterScript =
  [ CMachine 1 0 128 8,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 43,
    CNew 2 KThunk [] Nothing,
    CNew 3 KNode [] Nothing,
    CGlobal 0 (VHeap 3),
    CPush 2 (FSUpdate 2),
    CPush 3 (FSNormal [] Nothing []),
    CFork 4 4 (VHeap 2),
    CYield,
    CBlock 2,
    CCollect,
    CCycle,
    CEnter 2 (Just (VHeap 3))
  ]
    <> replicate 8 CCollect

-- | The initial thread blocks on an MVar, and a frame of its stack names a
-- gen1 object. A gen1 collection copies the thread record into gen2. Then
-- the MVar and its waiter die, but the record in gen2 keeps the stack. The
-- next gen1 collection must scan the frames of the kept stack. If it does
-- not, the frame keeps the address of the freed gen1 block, and the
-- snapshot of the next gen2 cycle reads that address.
deadMVarScript :: [Command]
deadMVarScript =
  [CMachine 3 8 128 0]
    <> [CSSrt slot Nothing | slot <- [0 .. 11]]
    <> [CCurrentSrt Nothing, CPush 1 FSStop, CFill 7, CReserve 23]
    <> [CNew identity KNode [] Nothing | identity <- [2 .. 6]]
    <> [CNew 7 KThunk [] Nothing]
    <> [CGlobal index (VHeap 2) | index <- [0 .. 2]]
    <> [CRoot index (VHeap (if index == 1 then 7 else 2)) | index <- [0 .. 7]]
    <> [CSUpdate 0 (VHeap 2), CPush 2 (FSNormal [] Nothing []), CFork 8 3 (VHeap 2), CCollect]
    <> [CFill 21, CReserve 42, CMVar 9, CNew 10 KThunk [] Nothing, CNew 11 KNode [] Nothing, CMVar 12]
    <> [CGlobal 0 (VHeap 9), CGlobal 1 (VHeap 9)]
    <> [CRoot 1 (VHeap 9), CRoot 2 (VHeap 9), CRoot 3 (VHeap 9), CRoot 5 (VHeap 10), CRoot 6 (VHeap 12), CRoot 7 (VHeap 9)]
    <> [ CFork 13 4 (VHeap 2),
         CPush 5 (FSForward [True, True] Nothing [VNull, VHeap 9]),
         CSUpdate 1 (VHeap 2),
         CTake 12,
         CPush 6 (FSUpdate 10),
         CSUpdate 2 (VHeap 2),
         CSUpdate 3 (VHeap 2),
         CPush 7 (FSNormal [] Nothing []),
         CCollectGeneration 1
       ]
    <> [CFill 1, CReserve 5, CNew 14 KNode [] Nothing]
    <> [CGlobal index (VHeap 14) | index <- [0 .. 2]]
    <> [CRoot index (VHeap 14) | index <- [0, 1, 2, 4, 5, 6, 7]]
    <> [CStable (VHeap 2)]
    <> [CSUpdate slot (VHeap 2) | slot <- [4 .. 7]]
    <> [CCollectGeneration 1, CSSet 8 0 VNull, CCycle, CCollect]

-- | The initial thread blocks on an MVar that only a static thunk names.
-- A frame of the blocked stack names a node, and the node names the
-- static thunk. Thus the full trace does not reach the thread, and the
-- cycle marks the static thunk stale. The snapshot of the cycle scans
-- the blocked stack as a root, and reaches the MVar and the thread through
-- the static thunk. Both must survive the end of the cycle.
staleStaticSnapshotScript :: [Command]
staleStaticSnapshotScript =
  [ CMachine 0 0 512 64,
    CSSrt 4 Nothing,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 48,
    CNew 2 KNode [True] Nothing,
    CMVar 3,
    CNew 4 KClosure [] Nothing,
    CSUpdate 4 (VHeap 3),
    CSet 2 0 (VStatic 4),
    CPush 2 (FSNormal [True] Nothing [VHeap 2]),
    CFork 5 3 (VHeap 4),
    CTake 3,
    CCollect,
    CCycle,
    CCollect,
    CCollect,
    CCollect
  ]

-- | The free variable of thunk 4 leads to node 3, then to static thunk 0,
-- and then to node 2. Thunk 4 is in gen2 when the first cycle claims it.
-- Then node 3 is not certainly live, so the model marks the static thunk
-- stale. But a gen2 thunk keeps its free variables, and the marker follows
-- them, so the static thunk and node 2 stay. The snapshot of the second
-- cycle must reach node 2 too. The mark slice is small,
-- so each cycle needs three commands.
staleStaticSecondCycleScript :: [Command]
staleStaticSecondCycleScript =
  [ CMachine 0 1 128 64,
    CSSrt 0 Nothing,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 8,
    CNew 2 KNode [] Nothing,
    CNew 3 KNode [True] Nothing,
    CNew 4 KThunk [True] Nothing,
    CSet 3 0 (VStatic 0),
    CSet 4 0 (VHeap 3),
    CRoot 0 (VHeap 4),
    CSUpdate 0 (VHeap 2),
    CCollectGeneration 1,
    CCollectGeneration 1,
    CPush 2 (FSUpdate 4),
    CCycle,
    CCycle,
    CCycle,
    CCycle,
    CCycle,
    CCycle
  ]

-- | The first collection finds key 2 dead, so finalizer 3 goes on the
-- queue, which is a root. Object 3 is then the key of a second weak object,
-- and nothing else names object 3. The value of the weak object names static
-- thunk 0, and the static thunk names node 4. The model cannot be sure that
-- object 3 is on the queue, so the full collection marks the static thunk
-- stale. But the queue keeps the key, thus the static thunk and node 4 stay.
staleStaticFinalizerScript :: [Command]
staleStaticFinalizerScript =
  [ CMachine 0 1 512 0,
    CPush 1 FSStop,
    CReserve 32,
    CArray 2 1 Nothing,
    CArray 3 1 Nothing,
    CRoot 0 (VHeap 3),
    CLiveWeak 2 3 3,
    CCollect,
    CReserve 32,
    CNew 4 KNode [] Nothing,
    CNew 5 KNode [True] Nothing,
    CSet 5 0 (VStatic 0),
    CSUpdate 0 (VHeap 4),
    CLiveWeak 3 5 3,
    CRoot 0 VNull,
    CCollectGeneration 2
  ]

-- | The initial thread blocks on an MVar, and only static thunk 0 names
-- the MVar. No code reaches the static thunk, but a young collection scans
-- each updated static thunk. Thus the collection at the start of the cycle
-- keeps the MVar and its waiter. The MVar goes into gen2, and the waiter
-- stays young. The snapshot scans each young object as a root, so the
-- waiter keeps the thread, and the wait of the thread keeps the MVar. Both
-- are dead at the snapshot, but the cycle must not free them.
youngWaiterSnapshotScript :: [Command]
youngWaiterSnapshotScript =
  [ CMachine 0 1 2048 256,
    CPush 1 FSStop,
    CReserve 34,
    CMVar 2,
    CSUpdate 0 (VHeap 2),
    CFork 3 2 (VHeap 2),
    CTake 2,
    CCycle,
    CCollect
  ]

-- | The initial thread claims a thunk and then blocks on an MVar. Only a
-- global names the MVar, and the script then clears the global. A root
-- still names the claimed thunk, and the thunk names the thread as its
-- owner. The collector visits the wait of each thread record that it
-- keeps, so a full collection keeps the MVar too.
claimedOwnerMVarScript :: [Command]
claimedOwnerMVarScript =
  [ CMachine 1 1 512 0,
    CCurrentSrt Nothing,
    CPush 1 FSStop,
    CReserve 32,
    CNew 2 KClosure [] Nothing,
    CNew 3 KThunk [] Nothing,
    CMVar 4,
    CGlobal 0 (VHeap 4),
    CRoot 0 (VHeap 3),
    CPush 2 (FSUpdate 3),
    CPush 3 (FSNormal [] Nothing []),
    CFork 5 4 (VHeap 2),
    CTake 4,
    CGlobal 0 VNull,
    CCollectGeneration 2
  ]

-- | Run one fixed script and compare the driver's reports with the model.
checkScript :: IO Driver -> [Command] -> IO ()
checkScript getDriver script = do
  driver <- getDriver
  result <- runScript driver (renderScript script)
  output <- either assertFailure pure result
  reports <- either assertFailure pure (parseReports output)
  let problems = replay script reports
  assertBool ("driver output:\n" <> unlines output <> unlines problems) (null problems)
  assertBool "the script reports a collection" (not (Map.null reports))

-- The coverage targets below need enough scripts: a hundred scripts
-- miss a target that one script in fifty reaches, and the property then
-- fails without a defect.
prop_collect :: IO Driver -> Property
prop_collect getDriver = withTests 500 . property $ do
  script <- forAllWith renderScript genScript
  driver <- evalIO getDriver
  result <- evalIO (runScript driver (renderScript script))
  case result of
    Left message -> do
      annotate message
      failure
    Right output ->
      case parseReports output of
        Left message -> do
          annotate ("driver output:\n" <> unlines output)
          annotate message
          failure
        Right reports -> do
          let problems = replay script reports
              has predicate = any predicate script
              reportHas predicate = any predicate (Map.elems reports)
              -- A local collection at a reservation that left a young
              -- object of another capability in place.
              localBeside (index, CReserve _, model) = case Map.lookup index reports of
                Just report ->
                  rCollected report < 2
                    && not (rBridge report)
                    && or [Map.findWithDefault 0 identity (mOwner model) /= mHeapIndex model | (identity, 0) <- Map.toList (rAges report)]
                Nothing -> False
              localBeside _ = False
          classify (fromString "several collections") (Map.size reports > 1)
          classify (fromString "gen1 collection") (reportHas ((== 1) . rCollected))
          classify (fromString "full collection") (reportHas ((== 2) . rCollected))
          classify (fromString "gen2 cycle spans collections") (reportHas (\r -> rFinish r && not (rCycleStart r) && rCollected r < 2))
          classify (fromString "collection at a reservation") (or [Map.member index reports | (index, CReserve _) <- zip [0 ..] script])
          classify (fromString "thunk update") (has (\case CEnter _ (Just _) -> True; _ -> False))
          classify (fromString "static thunk update") (has (\case CSUpdate {} -> True; _ -> False))
          classify (fromString "large array") (has (\case CArray _ count _ -> count >= largeArrayElements; _ -> False))
          classify (fromString "promotion by a copy") (or [Map.notMember index reports | (index, CPromote {}) <- zip [0 :: Int ..] script])
          classify (fromString "promotion by a collection") (or [Map.member index reports | (index, CPromote {}) <- zip [0 :: Int ..] script])
          classify (fromString "allocation in the nursery of another capability") (has (\case CHeap index -> index > 0; _ -> False))
          classify (fromString "local collection beside another local heap") (any localBeside (zip3 [0 ..] script (scanl (flip applyCommand) emptyModel script)))
          classify (fromString "several threads") (has (\case CFork {} -> True; _ -> False))
          classify (fromString "thread blocks on an MVar") (has (\case CTake _ -> True; CRead _ -> True; CPut {} -> True; _ -> False))
          classify (fromString "thread blocks on a blackhole") (has (\case CBlock _ -> True; _ -> False))
          classify (fromString "exception") (has (\case CRaise _ -> True; _ -> False))
          classify (fromString "stack of several chunks") (maximum (map deepestStack (scanl (flip applyCommand) emptyModel script)) > 1)
          classify (fromString "thread ends") (has (\case CEnter fid _ -> fid == 1; _ -> False) || has (\case CFork {} -> True; _ -> False))
          classify (fromString "tagged reference") (has (any isTagged . commandValues))
          classify (fromString "decoy word") (has (\case CSet _ _ (VDecoy _) -> True; _ -> False))
          classify (fromString "stable name") (has (\case CStable _ -> True; _ -> False))
          classify (fromString "weak object") (has (\case CWeak {} -> True; _ -> False))
          classify (fromString "live weak object") (has (\case CLiveWeak {} -> True; _ -> False))
          unless (null problems) $ do
            annotate ("driver output:\n" <> unlines output)
            annotate (unlines problems)
            failure

-- * Model

type Id = Int

type Fid = Int

-- | An ownerless thunk has its first free variable in field zero, as the
-- thunks of a program with an enumeration have. The runtime writes the owner
-- and the value there.
data Kind = KNode | KClosure | KThunk | KOwnerless | KPartial
  deriving (Eq, Show)

isThunk :: Kind -> Bool
isThunk kind = kind `elem` [KThunk, KOwnerless]

-- | A slot value. A decoy is the address of a live object written into a
-- non-pointer field, so the collector must leave it alone. A frame value
-- occurs only in the resumption of a thread and in the waiters of the
-- runtime. A tagged value is a heap or a static reference with a pointer
-- tag of one to seven in its low three bits. The collector must keep the
-- tag and the referent, and a reference through an indirection takes the
-- tag of the target field. A raise value is the closure that the runtime
-- makes when an exception unwinds the update frame of a claimed thunk. The
-- thunk becomes an indirection to it, and it keeps the exception alive. It
-- has no identity, so the driver reports it as the object of identity zero,
-- and no script names it.
data Value = VNull | VHeap Id | VStatic Int | VWord Word64 | VDecoy Id | VFrame Fid | VTagged Int Value | VRaise Value
  deriving (Eq, Show)

-- | The reference of a value without its pointer tag.
untagValue :: Value -> Value
untagValue (VTagged _ inner) = inner
untagValue value = value

isTagged :: Value -> Bool
isTagged VTagged {} = True
isTagged _ = False

-- | A thread blocked on an MVar or a blackhole: the thread, the frame it
-- continues with, and for a putter the value it offers.
data Waiter = Waiter
  { wThread :: Id,
    wFrame :: Fid,
    wValue :: Maybe Value
  }
  deriving (Eq, Show)

-- | How a suspended thread continues when the scheduler selects it.
data Resume
  = RNone
  | RApply Value Fid
  | RContinue Fid (Maybe Value)
  | RRaise Value Fid
  | -- | Evaluate the object, then continue into the frame with its value.
    -- The update of a thunk gives this resumption to a waiter when the
    -- result is not a value.
    REval Value Fid
  deriving (Eq, Show)

data Object
  = Object
      { oKind :: Kind,
        oPointers :: [Bool],
        oFields :: [Value],
        oSrt :: Maybe Int,
        -- | The thread that claimed the thunk. A pause of the thread claims
        -- the thunks of its update frames.
        oOwner :: Maybe Id
      }
  | Array [Value] (Maybe Int)
  | Ind Value
  | MVar MVarState
  | Thread ThreadState
  deriving (Eq, Show)

data MVarState = MVarState
  { mvValue :: Maybe Value,
    mvReaders :: [Waiter],
    mvTakers :: [Waiter],
    mvPutters :: [Waiter]
  }
  deriving (Eq, Show)

data ThreadState = ThreadState
  { thResume :: Resume,
    -- | The topmost live frame, or nothing for a thread without frames.
    thTop :: Maybe Fid
  }
  deriving (Eq, Show)

data FrameKind = FNormal | FForward | FCatch | FPrompt | FUpdate | FStop
  deriving (Eq, Show)

-- | A continuation frame. Field zero of a frame is its parent; the fields
-- here are the ones after it.
data Frame = Frame
  { fKind :: FrameKind,
    fPointers :: [Bool],
    fFields :: [Value],
    fSrt :: Maybe Int,
    fParent :: Maybe Fid,
    fThread :: Id
  }
  deriving (Eq, Show)

-- | A static thunk is unevaluated, evaluated to a value, or stale: a
-- collection can free its value because no code reached the slot. No command
-- names a stale slot again. A stale slot keeps its last value, because the
-- snapshot of a cycle scans the stack of a thread that nothing reaches. If
-- such a stack names the slot, each cycle keeps the value.
data StaticThunk = SThunk | SInd Value | SStale Value
  deriving (Eq, Show)

data Model = Model
  { mHeap :: Map Id Object,
    -- | The live frames of every stack.
    mFrames :: Map Fid Frame,
    mNextId :: Id,
    mNextFid :: Fid,
    mGlobals :: [Value],
    mRoots :: [Value],
    -- | Weak referents of names retained by the driver, newest first.
    mStable :: [Value],
    -- | The key, the value, and the finalizer of each weak object that the
    -- script did not finalize. The driver does not run finalizers, so the
    -- finalizer of a dead weak object stays on the queue.
    mWeaks :: [(Id, Id, Id)],
    mRunning :: Id,
    mQueue :: [Id],
    -- | The waiters of each contended thunk, in wake order.
    mBlackholes :: Map Id [Waiter],
    -- | The update frames that a pause or a collection processed. A pause
    -- stops at the first of them.
    mProcessed :: Set Fid,
    -- | The thunks that had an update frame. A reservation can collect and
    -- claim the thunk of an update frame, which this model learns only
    -- from the report, and a later pop can drop the frame. The generator
    -- thus pushes one update frame for each thunk at most.
    mEntered :: Set Id,
    -- | The thunks of the update frames that a raise unwound while this
    -- model had no claim on them. A reservation can collect and claim such
    -- a thunk, which this model learns only from the report. The raise
    -- then updates the claimed thunk, and a later collection removes it,
    -- so the driver has no object for its name. The generator thus does
    -- not name these thunks, and 'liveness' does not follow them. The
    -- replay learns of each claim before the raise, so its set is empty.
    mUnwound :: Set Id,
    -- | The thunks that only a 'possiblePause' claimed. In the run, such a
    -- thunk can be without a claim. The replay learns of each collection,
    -- so its set is empty.
    mPossiblyClaimed :: Set Id,
    mStaticThunks :: [StaticThunk],
    mStaticThunkSrts :: [Maybe Int],
    mStaticNodes :: [[Value]],
    mStaticNodeSrts :: [Maybe Int],
    mSrts :: Map Int ([Int], [Int]),
    mCurrentSrt :: Maybe Int,
    -- | The number of capabilities. Each one has a nursery, and an epoch
    -- can allocate its objects in the nursery of any of them.
    mCapabilities :: Int,
    -- | The capability whose nursery gets the objects of new commands.
    mHeapIndex :: Int,
    -- | A script set the gen2 limit. A reservation can then collect gen1
    -- and start a gen2 cycle.
    mGen2Limit :: Bool,
    -- | Whether the script set the upper limit of gen1. A reservation then
    -- can collect gen1.
    mGen1Limit :: Bool,
    -- | The capability that allocated each object. A young object belongs
    -- to the local heap of that capability, and a local collection of
    -- another capability leaves it alone.
    mOwner :: Map Id Int,
    -- | The generation of each heap object after the last reported
    -- collection. An object the driver has not reported is in the nursery.
    mAges :: Map Id Int,
    -- | The objects that a promotion can have copied. A copy and its
    -- original can both survive, so the age of such an object is the age
    -- of either.
    mPromoted :: Set Id,
    -- | Whether the last command ran an escape collection: a store into a
    -- global object whose promotion reached a mutable object.
    mEscapeCollected :: Bool,
    -- | Whether the last command can have run an escape collection: a
    -- store into a global object whose promotion reached a raise closure.
    mEscapeMayCollect :: Bool,
    -- | While a gen2 cycle is active: the gen2 objects that were dead at
    -- its snapshot. The cycle frees them when it ends.
    mSnapshotDead :: Maybe (Set Id),
    -- | Whether the runtime would have stopped the program: a precondition
    -- of a command did not hold. The generator never emits such a command.
    mFailed :: Bool
  }
  deriving (Show)

staticThunkCount, staticNodeCount, staticNullaryCount, staticRootedCount, staticCount, staticNodeFields :: Int
staticThunkCount = 8
staticNodeCount = 4
staticNullaryCount = 4
staticRootedCount = staticThunkCount + staticNodeCount
staticCount = staticRootedCount + staticNullaryCount
staticNodeFields = 2

-- | The identity of the initial thread.
initialThread :: Id
initialThread = 1

emptyModel :: Model
emptyModel =
  Model
    { mHeap = Map.singleton initialThread (Thread (ThreadState RNone Nothing)),
      mFrames = Map.empty,
      mNextId = initialThread + 1,
      mNextFid = 1,
      mGlobals = [],
      mRoots = [],
      mStable = [],
      mWeaks = [],
      mRunning = initialThread,
      mQueue = [],
      mBlackholes = Map.empty,
      mProcessed = Set.empty,
      mEntered = Set.empty,
      mUnwound = Set.empty,
      mPossiblyClaimed = Set.empty,
      mStaticThunks = replicate staticThunkCount SThunk,
      mStaticThunkSrts = replicate staticThunkCount Nothing,
      mStaticNodes = replicate staticNodeCount (replicate staticNodeFields VNull),
      mStaticNodeSrts = replicate staticNodeCount Nothing,
      mSrts = Map.empty,
      mCurrentSrt = Nothing,
      mCapabilities = 1,
      mHeapIndex = 0,
      mGen2Limit = False,
      mGen1Limit = False,
      mOwner = Map.empty,
      mAges = Map.empty,
      mPromoted = Set.empty,
      mEscapeCollected = False,
      mEscapeMayCollect = False,
      mSnapshotDead = Nothing,
      mFailed = False
    }

-- | The words of an MVar on the 64-bit targets.
recordWords :: Int
recordWords = 11

-- | The words of a thread record on the 64-bit targets.
threadWords :: Int
threadWords = 17

-- | The words of an MVar waiter, a blackhole waiter with the queue that the
-- first waiter of a thunk makes, and a stable name.
mvarWaiterWords, blackholeWaiterWords, stableNameWords, weakWords :: Int
mvarWaiterWords = 6
blackholeWaiterWords = 11
stableNameWords = 4
weakWords = 7

-- | The words of frames one stack chunk holds. A chunk after the first one
-- of a stack starts with the forward frame of two words that
-- @aihc_stack_grow@ writes.
chunkWords :: Int
chunkWords = (4096 - 64) `div` 8

-- | The number of chunks the deepest stack of the model takes. A frame
-- that does not fit in the rest of a chunk starts the next one, as
-- @aihc_stack_push@ places it.
deepestStack :: Model -> Int
deepestStack model = maximum (1 : [chunks (reverse (chainOf top)) | Thread (ThreadState _ (Just top)) <- Map.elems (mHeap model)])
  where
    chainOf fid = case Map.lookup fid (mFrames model) of
      Just frame -> fid : maybe [] chainOf (fParent frame)
      Nothing -> []
    chunks = go 1 0
    go count _ [] = count
    go count used (fid : rest) =
      let size = 1 + length (fFields (mFrames model Map.! fid)) + (if fKind (mFrames model Map.! fid) == FStop then 0 else 1)
          capacity = if count == 1 then chunkWords else chunkWords - 2
       in if used + size > capacity then go (count + 1) (2 + size) rest else go count (used + size) rest

-- | The young objects that a promotion of an object reaches, whether the
-- promotion collects, and every object it reaches. The promotion goes
-- through young objects only. A global object is promoted already, so the
-- promotion stops at it, also when it names a young object.
-- It collects when it reaches a mutable object or a thunk: the driver gives
-- the runtime no top frame for the pause walk, so the runtime cannot know
-- that a thunk is not under evaluation. The generator knows only the ages
-- that its promotions give, because only the reports give the others. An
-- object is never younger at the replay, so the replay reaches a part of
-- what the generator reaches. The result is Nothing by a rule that holds
-- for each part: when the reached objects include an object with a stable
-- name, because the name holds the original weakly and the original can
-- die while its copy lives.
--
-- A raise closure is a thunk, and the walk reaches it through the young
-- indirection that the raise made. The closure has no identity, so the
-- model does not know its age. A young closure stops a copy, but the
-- runtime does not follow an old closure. Thus the promotion can collect,
-- and the walk stops at the closure. The model cannot forbid such a
-- promotion: a collection at a reservation can claim a thunk that the
-- generator does not know as claimed. Then only the replay knows the
-- raise closure.
promotionOf :: Model -> Id -> Maybe Promotion
promotionOf = promotionWith False

-- | The result of a promotion walk.
data Promotion = Promotion
  { -- | The young objects that the promotion reaches.
    pReached :: Set Id,
    -- | Whether the promotion collects.
    pCollects :: Bool,
    -- | Whether the promotion can collect because of a raise closure of an
    -- age that the model does not know.
    pMayCollect :: Bool,
    -- | Every object that the walk reaches.
    pSeen :: Set Id
  }

-- | 'promotionOf' after a pause of the running thread, which the runtime
-- makes when it knows the top frame: an unclaimed thunk is then not under
-- evaluation, and a copy takes it.
promotionWith :: Bool -> Model -> Id -> Maybe Promotion
promotionWith copyThunks model start = go (Promotion Set.empty False False Set.empty) [VHeap start]
  where
    young identity = Map.findWithDefault 0 identity (mAges model) < 2
    named = Set.fromList [identity | value <- mStable model, VHeap identity <- map untagValue [value, resolve model value]]
    go result [] = Just result
    go result (value : rest) = case value of
      VTagged _ inner -> go result (inner : rest)
      -- A young indirection leads to the raise closure.
      VRaise _ -> go result {pMayCollect = True} rest
      VHeap identity
        | Set.member identity (pSeen result) -> go result rest
        | Just (Ind target) <- Map.lookup identity (mHeap model) ->
            -- The runtime follows a young indirection only.
            if young identity then go result (target : rest) else go result rest
        | not (young identity) -> go (see identity result) rest
        | Set.member identity named -> Nothing
        | otherwise -> case Map.lookup identity (mHeap model) of
            Just (Object kind pointers fields _ owner) ->
              let mutable = (isThunk kind && not copyThunks) || isJust owner
               in go (reach mutable identity result) ([field | (True, field) <- zip pointers fields] <> rest)
            Just Thread {} -> go result rest
            Just _ -> go (reach True identity result) rest
            Nothing -> go result rest
      _ -> go result rest
    see identity result = result {pSeen = Set.insert identity (pSeen result)}
    reach collect identity result = see identity result {pReached = Set.insert identity (pReached result), pCollects = pCollects result || collect}

-- | The effect of a store of a value into an object when the machine has
-- several capabilities: when the object is global, the runtime promotes the
-- value. The rules of 'promotionOf' hold for a store into any object.
-- Nothing when they forbid the promotion.
escapeStore :: Bool -> Value -> Model -> Maybe Model
escapeStore = escapeStoreWith False

escapeStoreWith :: Bool -> Bool -> Value -> Model -> Maybe Model
escapeStoreWith copyThunks global value model = case untagValue value of
  VHeap identity
    | mCapabilities model > 1 -> case promotionWith copyThunks model identity of
        Nothing -> Nothing
        Just promotion ->
          let collect = pCollects promotion
           in Just
                model
                  { mPromoted = Set.union (pSeen promotion) (mPromoted model),
                    mAges = if global && not collect then foldr (`Map.insert` 2) (mAges model) (Set.toList (pReached promotion)) else mAges model,
                    mEscapeCollected = mEscapeCollected model || (global && collect),
                    mEscapeMayCollect = mEscapeMayCollect model || (global && pMayCollect promotion)
                  }
  _ -> Just model

-- | Whether a heap object is global: it is in gen2.
isGlobal :: Model -> Id -> Bool
isGlobal model identity = Map.findWithDefault 0 identity (mAges model) >= 2

-- | Whether a heap object is an array or an MVar.
isMutable :: Model -> Id -> Bool
isMutable model identity = case Map.lookup identity (mHeap model) of
  Just Array {} -> True
  Just MVar {} -> True
  _ -> False

-- | Follow heap indirections to the value they name. A reference through
-- an indirection takes the pointer tag of the target field, so the tag of
-- the reference to the indirection goes.
resolve :: Model -> Value -> Value
resolve model = go (1000 :: Int)
  where
    go 0 _ = error "indirection chain is too long"
    go fuel value = case untagValue value of
      VHeap identity
        | Just (Ind target) <- Map.lookup identity (mHeap model) -> go (fuel - 1) target
      _ -> value

setAt :: Int -> a -> [a] -> [a]
setAt index value list = [if position == index then value else old | (position, old) <- zip [0 ..] list]

-- * Commands

-- | The shape of a pushed frame.
data FrameSpec
  = FSNormal [Bool] (Maybe Int) [Value]
  | FSForward [Bool] (Maybe Int) [Value]
  | FSCatch (Maybe Int) Value
  | FSPrompt (Maybe Int) Value
  | FSUpdate Id
  | FSStop
  deriving (Eq, Show)

data Command
  = -- | Globals, root slots, nursery bytes, and the bytes of one mark slice,
    -- or zero for the default slice.
    CMachine Int Int Int Int
  | CCapabilities Int
  | -- | Start a gen2 cycle at the next collection of gen1 when gen2 has
    -- this many bytes or more.
    CGen2Limit Int
  | -- | Set the upper limit of gen1 of each capability, in bytes.
    CGen1Limit Int
  | -- | Set the gen2 bytes from which a cycle can fill the free slots of old
    -- segments, in bytes.
    CSparseLimit Int
  | -- | Allocate the objects of later commands in the nursery of this
    -- capability. Runtime operations allocate in the first nursery.
    CHeap Int
  | CSrt Int [Int] [Int]
  | CCurrentSrt (Maybe Int)
  | CSSrt Int (Maybe Int)
  | CFill Int
  | CReserve Int
  | CNew Id Kind [Bool] (Maybe Int)
  | CArray Id Int (Maybe Int)
  | CMVar Id
  | CSet Id Int Value
  | CSUpdate Int Value
  | CSSet Int Int Value
  | CGlobal Int Value
  | CRoot Int Value
  | CStable Value
  | -- | Make a weak object with a key, a value, and a finalizer, and finalize
    -- it.
    CWeak Id Id Id
  | -- | Make a weak object with a mutable key, a value, and a finalizer.
    CLiveWeak Id Id Id
  | -- | Promote an object and store the result in a global.
    CPromote Id Int
  | CPush Fid FrameSpec
  | CEnter Fid (Maybe Value)
  | CRaise Value
  | CYield
  | CFork Id Fid Value
  | CBlock Id
  | -- | Another worker is between the two stores of the claim of a thunk for
    -- a thread. The next command finds the state Claiming.
    CClaiming Id Id
  | CTake Id
  | CRead Id
  | CPut Id Value
  | CCollect
  | CCollectGeneration Int
  | -- | Collect the nursery and gen1 and start a gen2 cycle.
    CCycle
  deriving (Eq, Show)

renderValue :: Value -> String
renderValue VNull = "n"
renderValue (VHeap identity) = 'h' : show identity
renderValue (VStatic slot) = 's' : show slot
renderValue (VWord word) = 'w' : showHex word ""
renderValue (VDecoy identity) = 'a' : show identity
renderValue (VRaise _) = error "a script cannot name a raise value"
renderValue (VFrame fid) = 'f' : show fid
renderValue (VTagged tag inner) = renderValue inner <> "+" <> show tag

renderSrt :: Maybe Int -> String
renderSrt = maybe "-1" show

renderBitmap :: [Bool] -> String
renderBitmap [] = "-"
renderBitmap pointers = map (\p -> if p then '1' else '0') pointers

renderCommand :: Command -> String
renderCommand command = unwords $ case command of
  CMachine globals roots bytes slice -> ["machine", show globals, show roots, show bytes, show slice]
  CCapabilities count -> ["capabilities", show count]
  CGen2Limit bytes -> ["gen2limit", show bytes]
  CGen1Limit bytes -> ["gen1limit", show bytes]
  CSparseLimit bytes -> ["sparselimit", show bytes]
  CHeap index -> ["heap", show index]
  CSrt index objects children -> ["srt", show index, show (length objects), show (length children)] <> map (('s' :) . show) objects <> map show children
  CCurrentSrt srt -> ["current_srt", renderSrt srt]
  CSSrt slot srt -> ["ssrt", show slot, renderSrt srt]
  CFill keep -> ["fill", show keep]
  CReserve count -> ["reserve", show count]
  CNew identity kind pointers srt -> ["new", show identity, kindName kind, renderBitmap pointers, renderSrt srt]
  CArray identity count srt -> ["array", show identity, show count, renderSrt srt]
  CMVar identity -> ["mvar", show identity]
  CSet identity index value -> ["set", show identity, show index, renderValue value]
  CSUpdate slot value -> ["supdate", show slot, renderValue value]
  CSSet slot index value -> ["sset", show slot, show index, renderValue value]
  CGlobal index value -> ["global", show index, renderValue value]
  CRoot index value -> ["root", show index, renderValue value]
  CStable value -> ["stable", renderValue value]
  CLiveWeak key value finalizer -> "liveweak" : map (renderValue . VHeap) [key, value, finalizer]
  CWeak key value finalizer -> "weak" : map (renderValue . VHeap) [key, value, finalizer]
  CPromote identity index -> ["promote", renderValue (VHeap identity), show index]
  CPush fid spec -> ["push", show fid] <> renderSpec spec
  CEnter fid value -> ["enter", show fid] <> maybe [] (pure . renderValue) value
  CRaise value -> ["raise", renderValue value]
  CYield -> ["yield"]
  CFork identity fid action -> ["fork", show identity, show fid, renderValue action]
  CBlock identity -> ["block", renderValue (VHeap identity)]
  CClaiming thunk owner -> ["claiming", renderValue (VHeap thunk), renderValue (VHeap owner)]
  CTake identity -> ["take", renderValue (VHeap identity)]
  CRead identity -> ["read", renderValue (VHeap identity)]
  CPut identity value -> ["put", renderValue (VHeap identity), renderValue value]
  CCollect -> ["collect"]
  CCollectGeneration generation -> ["collect", show generation]
  CCycle -> ["cycle"]
  where
    renderSpec spec = case spec of
      FSNormal pointers srt values -> ["normal", renderBitmap pointers, renderSrt srt] <> map renderValue values
      FSForward pointers srt values -> ["forward", renderBitmap pointers, renderSrt srt] <> map renderValue values
      FSCatch srt handler -> ["catch", renderSrt srt, renderValue handler]
      FSPrompt srt tag -> ["prompt", renderSrt srt, renderValue tag]
      FSUpdate thunk -> ["update", renderValue (VHeap thunk)]
      FSStop -> ["stop"]

kindName :: Kind -> String
kindName KNode = "node"
kindName KClosure = "closure"
kindName KThunk = "thunk"
kindName KOwnerless = "ownerless"
kindName KPartial = "partial"

frameKindName :: FrameKind -> String
frameKindName FNormal = "normal"
frameKindName FForward = "forward"
frameKindName FCatch = "catch"
frameKindName FPrompt = "prompt"
frameKindName FUpdate = "update"
frameKindName FStop = "stop"

renderScript :: [Command] -> String
renderScript = unlines . map renderCommand

-- * The step function

-- | Apply the effect of one command. A collection changes nothing in the
-- model: the replay reads what it kept from the report of the driver. A
-- command whose precondition does not hold sets the failure flag.
applyCommand :: Command -> Model -> Model
applyCommand command model = case command of
  CMachine globals roots _ _ -> emptyModel {mGlobals = replicate globals VNull, mRoots = replicate roots VNull}
  CSrt index objects children -> model {mSrts = Map.insert index (objects, children) (mSrts model)}
  CCurrentSrt srt -> model {mCurrentSrt = srt}
  CSSrt slot srt
    | slot < staticThunkCount -> model {mStaticThunkSrts = setAt slot srt (mStaticThunkSrts model)}
    | otherwise -> model {mStaticNodeSrts = setAt (slot - staticThunkCount) srt (mStaticNodeSrts model)}
  CCapabilities count -> model {mCapabilities = count}
  CGen2Limit _ -> model {mGen2Limit = True}
  CGen1Limit _ -> model {mGen1Limit = True}
  CSparseLimit _ -> model
  CHeap index -> model {mHeapIndex = index}
  CFill _ -> model
  CReserve _ -> model
  CNew identity kind pointers srt ->
    insertObject identity (Object kind pointers [if p then VNull else VWord 0 | p <- pointers] srt Nothing)
  CArray identity count srt -> insertObject identity (Array (replicate count VNull) srt)
  CMVar identity -> insertObject identity (MVar (MVarState Nothing [] [] []))
  CSet identity index value -> adjustObject identity $ \case
    Object kind pointers fields srt owner -> Object kind pointers (setAt index value fields) srt owner
    Array elements srt -> Array (setAt index value elements) srt
    other -> error ("set on " <> show other)
  CSUpdate slot value -> case escapeStore True value model of
    Just escaped -> escaped {mStaticThunks = setAt slot (SInd value) (mStaticThunks escaped)}
    Nothing -> failed
  CSSet slot index value ->
    let node = slot - staticThunkCount
     in model {mStaticNodes = setAt node (setAt index value (mStaticNodes model !! node)) (mStaticNodes model)}
  CGlobal index value -> model {mGlobals = setAt index value (mGlobals model)}
  CRoot index value -> model {mRoots = setAt index value (mRoots model)}
  -- The runtime gives one name to an object, and it looks the object up
  -- through the indirections of the names it holds.
  -- With several capabilities, the name of a young object runs the
  -- collection of an escape first. The original of a promotion by a copy
  -- is young until the next collection of its generation, and the model
  -- does not know which of the two objects the driver names.
  CStable value
    | mCapabilities model > 1,
      VHeap identity <- untagValue value,
      Set.member identity (mPromoted model) ->
        let after = applyCommand command model {mCapabilities = 1, mEscapeMayCollect = True}
         in after {mCapabilities = mCapabilities model}
  CStable value
    | mCapabilities model > 1,
      VHeap identity <- untagValue value,
      not (isGlobal model identity) ->
        let after = applyCommand command model {mCapabilities = 1, mEscapeCollected = True}
         in after {mCapabilities = mCapabilities model}
  CStable value
    | resolve model value `elem` map (resolve model) (mStable model) -> model
    | otherwise -> model {mStable = value : mStable model}
  -- With several capabilities, the weak object of a young mutable key is
  -- local. Each other weak object with a young field runs the collection of
  -- an escape first. The object is finalized, so it keeps nothing alive.
  CWeak key value finalizer
    | not (isGlobal model key), isMutable model key -> model
    | mCapabilities model > 1, not (all (isGlobal model) [key, value, finalizer]) -> model {mEscapeCollected = True}
    | otherwise -> model
  CLiveWeak key value finalizer ->
    let made = applyCommand (CWeak key value finalizer) model
     in made {mWeaks = (key, value, finalizer) : mWeaks made}
  -- A promotion that collects is a pause of the running thread. The pause
  -- claims the thunk of each update frame, and a later raise updates the
  -- claimed thunks.
  CPromote identity index -> case promotionOf model identity of
    Nothing -> failed
    Just promotion ->
      let stored = model {mGlobals = setAt index (VHeap identity) (mGlobals model), mPromoted = Set.union (pSeen promotion) (mPromoted model)}
       in if pCollects promotion
            then possiblePause stored
            else stored {mAges = foldr (`Map.insert` 2) (mAges model) (Set.toList (pReached promotion))}
  CPush fid spec -> pushFrame fid spec model
  CEnter fid value -> case Map.lookup fid (mFrames model) of
    Just frame | fThread frame == mRunning model -> continueInto (mRunning model) fid value model
    _ -> failed
  CRaise exception -> case runningTop model of
    Just top -> raise (mRunning model) exception top model
    Nothing -> failed
  CYield -> case runningTop model of
    Just top -> schedule (enqueue (mRunning model) (suspend (mRunning model) (RContinue top Nothing) (pause model)))
    Nothing -> failed
  CFork identity fid action ->
    let thread = Thread (ThreadState (RApply action fid) (Just fid))
        frame = Frame FStop [] [] Nothing Nothing identity
     in enqueue identity (insertObject identity thread) {mFrames = Map.insert fid frame (mFrames model), mNextFid = max (mNextFid model) (fid + 1)}
  CBlock thunk -> case (Map.lookup thunk (mHeap model), runningTop model) of
    (Just (Object (isThunk -> True) _ _ _ (Just owner)), Just top)
      | owner == mRunning model -> failed
      | otherwise ->
          let waiter = Waiter (mRunning model) top Nothing
           in schedule (pause model {mBlackholes = Map.insertWith (flip (<>)) thunk [waiter] (mBlackholes model)})
    _ -> failed
  -- The claim ends during the next command, so the model has no such state.
  CClaiming _ _ -> model
  CTake identity -> withMVar identity $ \mvar top -> case mvValue mvar of
    Nothing -> schedule (pause (storeMVar identity mvar {mvTakers = mvTakers mvar <> [Waiter (mRunning model) top Nothing]} model))
    Just value -> case mvPutters mvar of
      [] -> continueInto (mRunning model) top (Just value) (storeMVar identity mvar {mvValue = Nothing} model)
      putter : rest ->
        continueInto (mRunning model) top (Just value) $
          wake putter Nothing (storeMVar identity mvar {mvValue = wValue putter, mvPutters = rest} model)
  CRead identity -> withMVar identity $ \mvar top -> case mvValue mvar of
    Nothing -> schedule (pause (storeMVar identity mvar {mvReaders = mvReaders mvar <> [Waiter (mRunning model) top Nothing]} model))
    Just value -> continueInto (mRunning model) top (Just value) model
  -- With several capabilities, a put pauses the thread, and a put into a
  -- global MVar promotes the value.
  CPut identity value
    | mCapabilities model > 1,
      Nothing <- escapeStoreWith True (isGlobal model identity) value (pause model) ->
        failed
  CPut identity value -> putInto identity value (if mCapabilities model > 1 then fromMaybe model (escapeStoreWith True (isGlobal model identity) value (pause model)) else model)
  CCollect -> pause model
  CCollectGeneration generation -> staleStatics (generation == 2) (pause model)
  CCycle -> staleStatics True (pause model)
  where
    failed = model {mFailed = True}
    insertObject identity object =
      model {mHeap = Map.insert identity object (mHeap model), mNextId = max (mNextId model) (identity + 1), mOwner = Map.insert identity (mHeapIndex model) (mOwner model)}
    adjustObject identity change = model {mHeap = Map.adjust change identity (mHeap model)}
    withMVar identity continue = case (Map.lookup identity (mHeap model), runningTop model) of
      (Just (MVar mvar), Just top) -> continue mvar top
      _ -> failed
    putInto identity value base = case (Map.lookup identity (mHeap base), runningTop base) of
      (Just (MVar mvar), Just top) -> case mvValue mvar of
        Just _ -> schedule (pause (storeMVar identity mvar {mvPutters = mvPutters mvar <> [Waiter (mRunning base) top (Just value)]} base))
        Nothing ->
          let woken = foldl' (\m reader -> wake reader (Just value) m) base (mvReaders mvar)
              (mvar', afterTaker) = case mvTakers mvar of
                [] -> (mvar {mvValue = Just value, mvReaders = []}, woken)
                taker : rest -> (mvar {mvReaders = [], mvTakers = rest}, wake taker (Just value) woken)
           in continueInto (mRunning base) top Nothing (storeMVar identity mvar' afterTaker)
      _ -> failed

storeMVar :: Id -> MVarState -> Model -> Model
storeMVar identity mvar model = model {mHeap = Map.insert identity (MVar mvar) (mHeap model)}

threadOf :: Id -> Model -> ThreadState
threadOf identity model = case Map.lookup identity (mHeap model) of
  Just (Thread thread) -> thread
  _ -> error ("thread " <> show identity <> " is not in the model")

storeThread :: Id -> ThreadState -> Model -> Model
storeThread identity thread model = model {mHeap = Map.insert identity (Thread thread) (mHeap model)}

runningTop :: Model -> Maybe Fid
runningTop model = thTop (threadOf (mRunning model) model)

-- | The pause of the running thread: claim the thunk of each update frame
-- that no pause processed, from the top, and stop at the first processed
-- frame. A thunk that is claimed stays as it is. A collection is a pause of
-- the running thread, because the other threads paused when they stopped.
pause :: Model -> Model
pause model = (claimEvaluations model) {mPossiblyClaimed = Set.empty}

-- | A pause that the generator expects, but that the run can leave out: a
-- promotion does not collect when a reservation already made the object
-- global.
possiblePause :: Model -> Model
possiblePause model = after {mPossiblyClaimed = mPossiblyClaimed model <> claimed}
  where
    after = claimEvaluations model
    claimed = Set.fromList [thunk | (thunk, Object (isThunk -> True) _ _ _ (Just _)) <- Map.toList (mHeap after), Just (Object (isThunk -> True) _ _ _ Nothing) <- [Map.lookup thunk (mHeap model)]]

claimEvaluations :: Model -> Model
claimEvaluations model = go (runningTop model) model
  where
    running = mRunning model
    go Nothing current = current
    go (Just fid) current = case Map.lookup fid (mFrames current) of
      Nothing -> current
      Just frame -> case fKind frame of
        FStop -> current
        FUpdate
          | Set.member fid (mProcessed current) -> current
          | otherwise ->
              let claimed = case fFields frame of
                    [VHeap thunk] -> case Map.lookup thunk (mHeap current) of
                      Just (Object kind pointers fields srt Nothing)
                        | isThunk kind ->
                            current {mHeap = Map.insert thunk (Object kind pointers fields srt (Just running)) (mHeap current)}
                      _ -> current
                    _ -> current
               in go (fParent frame) claimed {mProcessed = Set.insert fid (mProcessed claimed)}
        _ -> go (fParent frame) current

-- | Push a frame on the stack of the running thread.
pushFrame :: Fid -> FrameSpec -> Model -> Model
pushFrame fid spec model = case (spec, runningTop model) of
  (FSStop, Nothing) -> push (Frame FStop [] [] Nothing Nothing running)
  (FSStop, Just _) -> failed
  (_, Nothing) -> failed
  (FSNormal pointers srt values, Just top) -> push (Frame FNormal pointers values srt (Just top) running)
  (FSForward pointers srt values, Just top) -> push (Frame FForward pointers values srt (Just top) running)
  (FSCatch srt handler, Just top) -> push (Frame FCatch [True] [handler] srt (Just top) running)
  (FSPrompt srt tag, Just top) -> push (Frame FPrompt [True] [tag] srt (Just top) running)
  (FSUpdate thunk, Just top) -> case Map.lookup thunk (mHeap model) of
    -- The entry writes nothing into the thunk. A pause claims it later.
    Just (Object (isThunk -> True) _ _ _ Nothing) -> (push (Frame FUpdate [True] [VHeap thunk] Nothing (Just top) running)) {mEntered = Set.insert thunk (mEntered model)}
    _ -> failed
  where
    running = mRunning model
    failed = model {mFailed = True}
    push = pushOn model
    pushOn before frame =
      let thread = threadOf running before
       in (storeThread running thread {thTop = Just fid} before)
            { mFrames = Map.insert fid frame (mFrames before),
              mNextFid = max (mNextFid before) (fid + 1),
              mProcessed = Set.delete fid (mProcessed before)
            }

-- | Pop the frames of a thread from its top down to a frame, inclusive.
popThrough :: Id -> Fid -> Model -> Model
popThrough thread target model =
  let frame = fromMaybe (error "popped frame is not live") (Map.lookup target (mFrames model))
      above = takeWhile (/= target) (chain (thTop (threadOf thread model)))
      chain Nothing = []
      chain (Just fid) = fid : chain (fParent =<< Map.lookup fid (mFrames model))
      record = threadOf thread model
   in (storeThread thread record {thTop = fParent frame} model)
        { mFrames = foldr Map.delete (mFrames model) (target : above)
        }

-- | Pop the frames of a thread above a frame, which becomes its top.
popAbove :: Id -> Fid -> Model -> Model
popAbove thread target model =
  let above = takeWhile (/= target) (chain (thTop (threadOf thread model)))
      chain Nothing = []
      chain (Just fid) = fid : chain (fParent =<< Map.lookup fid (mFrames model))
      record = threadOf thread model
   in (storeThread thread record {thTop = Just target} model)
        { mFrames = foldr Map.delete (mFrames model) above
        }

-- | The frame a continue helper enters for a continuation: the first frame
-- of its chain that is not a forward frame.
enteredFrame :: Fid -> Model -> Maybe Fid
enteredFrame fid model = case Map.lookup fid (mFrames model) of
  Just frame | fKind frame == FForward -> fParent frame >>= \parent -> enteredFrame parent model
  Just _ -> Just fid
  Nothing -> Nothing

-- | Continue into a frame of a thread with an optional value, as the entry
-- of the frame would: an update frame updates its thunk with the value and
-- wakes the waiters of the thunk, a stop frame ends the thread, and every
-- other frame runs its code, which the script spells out. The entry pops the
-- frames above the entered frame, and compiled code never pops an update
-- frame without the update of its thunk.
continueInto :: Id -> Fid -> Maybe Value -> Model -> Model
continueInto thread fid value model = case enteredFrame fid model of
  Nothing -> failed
  Just target
    | any passesUpdate (takeWhile (/= target) (chain (thTop (threadOf thread model)))) -> failed
  Just target ->
    let frame = fromMaybe (error "entered frame is not live") (Map.lookup target (mFrames model))
        popped = popThrough thread target model
     in case fKind frame of
          -- A thunk whose value leads back to itself is a loop, which no
          -- program reaches: the update would make an indirection cycle.
          FUpdate -> case (fFields frame, value) of
            ([VHeap thunk], Just result)
              | result /= VNull && untagValue (resolve model result) /= VHeap thunk,
                -- With several capabilities, the update can promote the
                -- result, and a stable name of the thunk would then lead to
                -- the copy while the original lives.
                mCapabilities model < 2 || VHeap thunk `notElem` mStable model,
                -- The update of a global thunk copies each unclaimed young
                -- thunk of the result without a pause walk. The runtime
                -- thus assumes that no such thunk is under evaluation. In
                -- a program, the young objects of the result are new since
                -- the evaluation of the global thunk started. So no update
                -- frame below names one of them.
                not (reachesEvaluation popped result) ->
                  maybe failed (update thunk result) (escapeStoreWith True (isGlobal model thunk) result popped)
            _ -> failed
          FStop -> schedule (storeThread thread (ThreadState RNone Nothing) popped)
          _ -> popped
  where
    failed = model {mFailed = True}
    chain Nothing = []
    chain (Just frame) = frame : chain (fParent =<< Map.lookup frame (mFrames model))
    passesUpdate frame = (fKind <$> Map.lookup frame (mFrames model)) == Just FUpdate
    update thunk result after =
      let waiters = Map.findWithDefault [] thunk (mBlackholes after)
          updated = after {mHeap = Map.insert thunk (Ind result) (mHeap after), mBlackholes = Map.delete thunk (mBlackholes after)}
       in foldl' (\m waiter -> wakeWithResult waiter result m) updated waiters

-- | Whether a copy of the value reaches a thunk that a live update frame
-- names and that can be without a claim.
reachesEvaluation :: Model -> Value -> Bool
reachesEvaluation current result = case untagValue result of
  VHeap identity
    | mCapabilities current > 1,
      Just promotion <- promotionWith True current identity ->
        any (`Set.member` pReached promotion) evaluated
  _ -> False
  where
    evaluated =
      [ thunk
      | Frame {fKind = FUpdate, fFields = [VHeap thunk]} <- Map.elems (mFrames current),
        Just (Object (isThunk -> True) _ _ _ owner) <- [Map.lookup thunk (mHeap current)],
        isNothing owner || Set.member thunk (mPossiblyClaimed current)
      ]

-- | Give a woken waiter its continuation and put its thread on the run
-- queue.
wake :: Waiter -> Maybe Value -> Model -> Model
wake waiter value model = enqueue (wThread waiter) (suspend (wThread waiter) (RContinue (wFrame waiter) value) model)

-- | Give a waiter of a thunk the result of the thunk. Compiled code reads
-- the value of a continuation without a check. Thus a waiter evaluates a
-- result that is not a value first: a heap thunk, an indirection, or a
-- static thunk. The runtime starts that evaluation from the result without
-- its tag.
wakeWithResult :: Waiter -> Value -> Model -> Model
wakeWithResult waiter result model
  | needsEval = enqueue (wThread waiter) (suspend (wThread waiter) (REval (untagValue result) (wFrame waiter)) model)
  | otherwise = wake waiter (Just result) model
  where
    needsEval = case untagValue result of
      VHeap identity -> case Map.lookup identity (mHeap model) of
        Just (Object (isThunk -> True) _ _ _ _) -> True
        Just Ind {} -> True
        _ -> False
      VStatic slot -> slot < staticThunkCount
      _ -> False

-- | The value that an evaluation of an object gives when it enters no
-- thunk code: the evaluation follows indirections and evaluated thunks.
-- The model gives no value for an evaluation that must enter a thunk, that
-- raises, or that follows a cycle, which no program reaches.
evaluatedValue :: Model -> Value -> Maybe Value
evaluatedValue model = go (1000 :: Int)
  where
    go 0 _ = Nothing
    go fuel value = case untagValue value of
      VHeap identity -> case Map.lookup identity (mHeap model) of
        Just (Ind (VRaise _)) -> Nothing
        Just (Ind target) -> go (fuel - 1) target
        Just (Object (isThunk -> True) _ _ _ _) -> Nothing
        _ -> Just value
      VStatic slot
        | slot < staticThunkCount -> case drop slot (mStaticThunks model) of
            SInd target : _ -> go (fuel - 1) target
            _ -> Nothing
      _ -> Just value

suspend :: Id -> Resume -> Model -> Model
suspend thread resume model = storeThread thread (threadOf thread model) {thResume = resume} model

enqueue :: Id -> Model -> Model
enqueue thread model = model {mQueue = mQueue model <> [thread]}

-- | Select the next runnable thread and give it its resumption.
schedule :: Model -> Model
schedule model = case mQueue model of
  [] -> model {mFailed = True}
  thread : rest ->
    let record = threadOf thread model
        selected = (storeThread thread record {thResume = RNone} model) {mQueue = rest, mRunning = thread}
     in case thResume record of
          RNone -> model {mFailed = True}
          RApply _ continuation -> popAbove thread continuation selected
          RContinue continuation value -> continueInto thread continuation value selected
          RRaise exception continuation -> raise thread exception continuation selected
          REval object continuation -> case evaluatedValue selected object of
            Just value -> continueInto thread continuation (Just value) selected
            Nothing -> model {mFailed = True}

-- | Raise an exception on a thread from a frame: the walk pops frames down
-- to a catch frame, abandons the thunks of the update frames it passes,
-- and applies the handler under the parent of the catch frame.
raise :: Id -> Value -> Fid -> Model -> Model
raise thread exception = go
  where
    go fid model = case Map.lookup fid (mFrames model) of
      Nothing -> model {mFailed = True}
      Just frame -> case fKind frame of
        FCatch -> case fParent frame of
          Just parent -> popAbove thread parent model
          Nothing -> model {mFailed = True}
        FUpdate -> case (fFields frame, fParent frame) of
          -- The raise pops the frame before it updates the thunk. An
          -- evaluation that the raise passed has ended, so its thunk is a
          -- usual thunk again, and the exception can name it.
          ([VHeap thunk], Just parent) -> go parent (abandon thunk (popAbove thread parent model))
          _ -> model {mFailed = True}
        FStop -> model {mFailed = True}
        _ -> maybe model {mFailed = True} (`go` model) (fParent frame)
    -- A thunk that this thread claimed cannot go back to the state Thunk,
    -- because the collector can delete its free variables. The runtime
    -- updates it with a closure that raises the exception again, and its
    -- waiters get the exception. The update stores the closure as a thunk
    -- update stores a value, so the escape rules of an update apply to the
    -- exception. A thunk that no pause of this model claimed stays as it
    -- is here. A collection at a reservation can have claimed it in the
    -- run, so the model puts it in mUnwound.
    abandon thunk model = case Map.lookup thunk (mHeap model) of
      Just (Object _ _ _ _ (Just owner))
        | owner == thread,
          not (reachesEvaluation model exception),
          Just escaped <- escapeStoreWith True (isGlobal model thunk) exception model ->
            let waiters = Map.findWithDefault [] thunk (mBlackholes escaped)
                updated = escaped {mHeap = Map.insert thunk (Ind (VRaise exception)) (mHeap escaped), mBlackholes = Map.delete thunk (mBlackholes escaped)}
             in foldl' (\m waiter -> enqueue (wThread waiter) (suspend (wThread waiter) (RRaise exception (wFrame waiter)) m)) updated waiters
        | owner == thread -> model {mFailed = True}
      -- If a collection claimed the thunk in the run, the update can promote
      -- the exception by a copy. Then a command must not name the old object.
      Just (Object _ _ _ _ Nothing) ->
        let promoted = case untagValue exception of
              VHeap identity | mCapabilities model > 1 -> maybe Set.empty pSeen (promotionWith True model identity)
              _ -> Set.empty
         in model {mUnwound = Set.insert thunk (mUnwound model), mPromoted = Set.union promoted (mPromoted model)}
      Just Object {} -> model
      other -> error ("abandoned thunk is " <> show other)

-- | Mark the evaluated static thunks that a full collection or a gen2
-- cycle frees the value of: the slots no live code reaches. A cycle
-- judges them at its snapshot, which is now. The model is conservative
-- for a cycle that ends later: it stops naming the slot at once.
staleStatics :: Bool -> Model -> Model
staleStatics full model
  | not full = model
  | otherwise =
      let live = liveStatics (liveness model)
          stale slot (SInd value) | not (Set.member slot live) = SStale value
          stale _ state = state
       in model {mStaticThunks = zipWith stale [0 ..] (mStaticThunks model)}

applyCommands :: [Command] -> Model -> Model
applyCommands commands model = foldl' (flip applyCommand) model commands

-- * Liveness

data Live = Live
  { liveHeap :: Set Id,
    liveFrames :: Set Fid,
    -- | The indirections a path from the roots passes through.
    liveInds :: Set Id,
    -- | The static objects live code reaches: through the current table,
    -- the tables of the live objects and frames, and their fields.
    liveStatics :: Set Int
  }

data Item = IHeap Id | IFrame Fid | IStatic Int | ISrt Int

-- | The heap objects, frames, and static objects a collection keeps:
-- everything the roots reach. The roots are the globals, the root slots,
-- the running thread and its continuation, the run queue, the blackhole
-- table, and the table of the running code. A minor collection does not
-- trace the static objects, but it scans every updated static thunk from
-- the remembered set, so what the model reaches through a static object
-- survives a minor collection as well.
--
-- The collector can delete the free variables of a claimed thunk, so what
-- only they reach is not certainly live. This liveness leaves them out.
-- 'possibleLiveness' keeps them, for the objects that can survive. In the
-- same way, a raise can have replaced a thunk in 'mUnwound', and then the
-- free variables and the table of the thunk are gone.
liveness :: Model -> Live
liveness = livenessWith CertainWeaks False False []

-- | The objects that the mutator can name. A command must not name an
-- object that only a weak object keeps, because the mutator gets such an
-- object only through a read barrier.
mutatorLiveness :: Model -> Live
mutatorLiveness = livenessWith NoWeaks False False []

-- | The objects that can survive: the free variables of a claimed thunk
-- are roots too.
possibleLiveness :: Model -> Live
possibleLiveness = livenessWith PossibleWeaks False True []

-- | The objects the snapshot of a gen2 cycle reaches. The snapshot scans
-- the top chunk of every stack, so the frames of a thread that nothing
-- reaches are roots of the snapshot as well, and what they name survives
-- the cycle. The marker traces the free variables of a claimed thunk.
--
-- The snapshot also scans each young object as a root, because the
-- barrier does not shade young objects. A young object can be dead: a
-- young collection keeps what a dead old object or an updated static
-- thunk names. The caller gives the values of the young objects at the
-- snapshot, and the cycle keeps what they reach.
snapshotLiveness :: [Value] -> Model -> Live
snapshotLiveness = livenessWith AllWeaks True True

-- | What the weak objects keep.
data Weaks
  = NoWeaks
  | -- | The value of a key that the roots reach, and each finalizer.
    CertainWeaks
  | -- | The same, but a finalizer on the queue also reaches keys. A weak
    -- object whose key died after such a finalizer went on the queue is
    -- still live.
    PossibleWeaks
  | -- | Each key, value, and finalizer. A cycle keeps the fields of the
    -- weak objects that the young collections decide.
    AllWeaks

livenessWith :: Weaks -> Bool -> Bool -> [Value] -> Model -> Live
livenessWith weaks stacksAreRoots claimedFields extraRoots model = case weaks of
  NoWeaks -> from extraRoots
  CertainWeaks -> from (finalizers <> keyed extraRoots)
  PossibleWeaks -> from (keyed (finalizers <> extraRoots))
  AllWeaks -> from ([VHeap identity | (key, value, _) <- mWeaks model, identity <- [key, value]] <> finalizers <> extraRoots)
  where
    from roots = livenessFrom stacksAreRoots claimedFields roots model
    finalizers = [VHeap finalizer | (_, _, finalizer) <- mWeaks model]
    -- The roots with the fields of each weak object whose key is live.
    keyed roots
      | null (mWeaks model) = roots
      | otherwise = grow [] (mWeaks model)
      where
        grow fields waiting =
          let live = liveHeap (from (fields <> roots))
              (found, others) = partition (\(key, _, _) -> Set.member key live) waiting
           in if null found then fields <> roots else grow (concat [[VHeap value, VHeap finalizer] | (_, value, finalizer) <- found] <> fields) others

livenessFrom :: Bool -> Bool -> [Value] -> Model -> Live
livenessFrom stacksAreRoots claimedFields extraRoots model = go initial (Live Set.empty Set.empty Set.empty Set.empty) Set.empty
  where
    rootValues =
      mGlobals model
        <> mRoots model
        <> [VHeap (mRunning model)]
        <> maybe [] (pure . VFrame) (runningTop model)
        <> map VHeap (mQueue model)
        <> concat [VHeap thunk : concatMap waiterValues waiters | (thunk, waiters) <- Map.toList (mBlackholes model)]
        <> [VFrame top | stacksAreRoots, Thread (ThreadState _ (Just top)) <- Map.elems (mHeap model)]
        <> extraRoots
    initial = concatMap fromValue rootValues <> fromSrt (mCurrentSrt model)
    fromValue value = case value of
      VHeap identity -> [IHeap identity]
      VFrame fid -> [IFrame fid]
      VStatic slot -> [IStatic slot]
      VTagged _ inner -> fromValue inner
      VRaise inner -> fromValue inner
      _ -> []
    fromSrt = maybe [] (pure . ISrt)
    children identity object = case object of
      Object _ _ _ _ (Just owner) | not claimedFields -> [VHeap owner]
      Thread _ -> objectChildren object <> Map.findWithDefault [] identity waits
      _ -> objectChildren object
    -- The collector visits the wait of each thread record that it keeps.
    -- Thus a kept thread keeps the MVar or the thunk that it waits on,
    -- also when nothing else names that MVar.
    waits =
      Map.fromListWith
        (<>)
        ( [ (wThread waiter, [VHeap mvar])
          | (mvar, MVar (MVarState _ readers takers putters)) <- Map.toList (mHeap model),
            waiter <- readers <> takers <> putters
          ]
            <> [(wThread waiter, [VHeap thunk]) | (thunk, waiters) <- Map.toList (mBlackholes model), waiter <- waiters]
        )
    go [] live _ = live
    go (item : rest) live seenSrts = case item of
      IHeap identity
        | Set.member identity (liveHeap live) || Set.member identity (liveInds live) -> go rest live seenSrts
        | otherwise -> case Map.lookup identity (mHeap model) of
            Just object
              | not claimedFields, Set.member identity (mUnwound model) -> go rest (keep object) seenSrts
            Just (Ind target) -> go (fromValue target <> rest) live {liveInds = Set.insert identity (liveInds live)} seenSrts
            Just object -> go (concatMap fromValue (children identity object) <> fromSrt (objectSrt object) <> rest) live {liveHeap = Set.insert identity (liveHeap live)} seenSrts
            Nothing -> error ("live object " <> show identity <> " is not in the model")
        where
          keep Ind {} = live {liveInds = Set.insert identity (liveInds live)}
          keep _ = live {liveHeap = Set.insert identity (liveHeap live)}
      IFrame fid
        | Set.member fid (liveFrames live) -> go rest live seenSrts
        | otherwise -> case Map.lookup fid (mFrames model) of
            Just frame -> go (concatMap fromValue (frameChildren frame) <> fromSrt (fSrt frame) <> rest) live {liveFrames = Set.insert fid (liveFrames live)} seenSrts
            Nothing -> error ("live frame " <> show fid <> " is not in the model")
      IStatic slot
        | Set.member slot (liveStatics live) -> go rest live seenSrts
        | otherwise ->
            let staticChildren
                  | slot < staticThunkCount = case mStaticThunks model !! slot of
                      SThunk -> fromSrt (mStaticThunkSrts model !! slot)
                      SInd target -> fromValue target
                      -- The generator keeps a stale slot out of every path.
                      SStale _ -> []
                  | slot < staticRootedCount =
                      let node = slot - staticThunkCount
                       in concatMap fromValue (mStaticNodes model !! node) <> fromSrt (mStaticNodeSrts model !! node)
                  | otherwise = []
             in go (staticChildren <> rest) live {liveStatics = Set.insert slot (liveStatics live)} seenSrts
      ISrt index
        | Set.member index seenSrts -> go rest live seenSrts
        | otherwise ->
            let (objects, srtChildren) = fromMaybe ([], []) (Map.lookup index (mSrts model))
             in go (map IStatic objects <> map ISrt srtChildren <> rest) live (Set.insert index seenSrts)

waiterValues :: Waiter -> [Value]
waiterValues waiter = [VHeap (wThread waiter), VFrame (wFrame waiter)] <> maybe [] pure (wValue waiter)

objectChildren :: Object -> [Value]
objectChildren object = case object of
  -- A claimed thunk names its owner in field zero.
  Object _ pointers fields _ owner -> maybe [] (pure . VHeap) owner <> [field | (True, field) <- zip pointers fields]
  Array elements _ -> elements
  Ind target -> [target]
  MVar (MVarState value readers takers putters) -> maybe [] pure value <> concatMap waiterValues (readers <> takers <> putters)
  -- The collector scans the stack of each live thread record from its top.
  -- A claim can keep the record of a blocked thread whose waiter is dead.
  Thread (ThreadState resume top) ->
    maybe [] (pure . VFrame) top <> case resume of
      RNone -> []
      RApply function continuation -> [function, VFrame continuation]
      RContinue continuation value -> VFrame continuation : maybe [] pure value
      RRaise exception continuation -> [exception, VFrame continuation]
      REval target continuation -> [target, VFrame continuation]

objectSrt :: Object -> Maybe Int
objectSrt object = case object of
  Object _ _ _ srt _ -> srt
  Array _ srt -> srt
  _ -> Nothing

frameChildren :: Frame -> [Value]
frameChildren frame = maybe [] (pure . VFrame) (fParent frame) <> [field | (True, field) <- zip (fPointers frame) (fFields frame)]

-- * Reports

data RValue = RNull | RHeap Id | RFrame Fid | RStatic Int | RWord Word64 | ROld | RTagged Int RValue
  deriving (Eq, Show)

data RWaiter = RWaiter RValue RValue (Maybe RValue)
  deriving (Eq, Show)

data RObject
  = RPlain String [RValue]
  | RMVar (Maybe RValue) [RWaiter] [RWaiter] [RWaiter]
  | RThread String [RValue]
  deriving (Eq, Show)

data RStackFrame = RStackFrame Fid String [RValue]
  deriving (Eq, Show)

data RStatic = RThunk | RInd RValue | RNode [RValue]
  deriving (Eq, Show)

data Report = Report
  { rCollected :: Int,
    rAges :: Map Id Int,
    rObjects :: Map Id RObject,
    rRunning :: RValue,
    rQueue :: [RValue],
    -- | Each live stack: its thread, its top, and its frames from the top.
    rStacks :: [(RValue, RValue, [RStackFrame])],
    rGlobals :: [RValue],
    rRoots :: [RValue],
    rStable :: [RValue],
    rBlackholes :: Map Id [(RValue, RValue)],
    rStatics :: Map Int RStatic,
    rViolations :: [String],
    -- | The values that the young waiters of the MVars name: the thread,
    -- the frame, and for a putter the value. A waiter has no identity, so
    -- only this list gives its generation.
    rYoung :: [RValue],
    -- | A gen2 cycle took its snapshot at this collection.
    rCycleStart :: Bool,
    -- | A gen2 cycle ended at this collection.
    rFinish :: Bool,
    -- | A bridge collection, which collects the local heaps of all
    -- capabilities, ran in this command.
    rBridge :: Bool
  }
  deriving (Show)

emptyReport :: Report
emptyReport = Report 0 Map.empty Map.empty RNull [] [] [] [] [] Map.empty Map.empty [] [] False False False

-- | Parse a report value. A reference can end with a plus sign and its
-- pointer tag.
parseRValue :: String -> Either String RValue
parseRValue token = case break (== '+') token of
  (reference, '+' : tag) -> RTagged <$> readNumber tag <*> parseRValue reference
  _ -> case token of
    "n" -> Right RNull
    'h' : rest -> RHeap <$> readNumber rest
    'f' : rest -> RFrame <$> readNumber rest
    's' : rest -> RStatic <$> readNumber rest
    'w' : rest -> RWord <$> readHexWord rest
    "o" -> Right ROld
    _ -> Left ("invalid report value " <> token)

readNumber :: String -> Either String Int
readNumber text = case reads text of
  [(value, "")] -> Right value
  _ -> Left ("invalid number " <> text)

readHexWord :: String -> Either String Word64
readHexWord text = case readHex text of
  [(value, "")] -> Right value
  _ -> Left ("invalid hex word " <> text)

-- | Parse a waiter list: a count and then the entries.
parseWaiters :: Bool -> [String] -> Either String ([RWaiter], [String])
parseWaiters withValue (count : rest) = do
  n <- readNumber count
  go n rest
  where
    go 0 remaining = Right ([], remaining)
    go n remaining = case splitAt (if withValue then 3 else 2) remaining of
      (entry, remaining')
        | length entry == (if withValue then 3 else 2) -> do
            values <- traverse parseRValue entry
            (more, final) <- go (n - 1 :: Int) remaining'
            let waiter = case values of
                  [thread, frame] -> RWaiter thread frame Nothing
                  [thread, frame, value] -> RWaiter thread frame (Just value)
                  _ -> error "waiter width"
            pure (waiter : more, final)
      _ -> Left "truncated waiter list"
parseWaiters _ [] = Left "missing waiter count"

-- | Parse the driver's output into reports keyed by command index.
parseReports :: [String] -> Either String (Map Int Report)
parseReports = go Map.empty
  where
    go reports [] = Right reports
    go reports (line : rest) = case words line of
      ["collection", index, generation] -> do
        command <- readNumber index
        collected <- readNumber generation
        (report, remaining) <- block emptyReport {rCollected = collected} rest
        go (Map.insert command report reports) remaining
      _ -> Left ("unexpected driver line " <> line)
    block _ [] = Left "report without end"
    block report (line : rest) = case words line of
      ["endcollection"] -> Right (report {rStacks = reverse (rStacks report)}, rest)
      ["cycle", "start"] -> block report {rCycleStart = True} rest
      ["finish"] -> block report {rFinish = True} rest
      ["bridge"] -> block report {rBridge = True} rest
      ["age", identity, generation] -> do
        key <- readNumber identity
        age <- readNumber generation
        block report {rAges = Map.insert key age (rAges report)} rest
      "obj" : identity : "mvar" : state -> do
        key <- readNumber identity
        (value, afterValue) <- case state of
          "full" : v : "readers" : more -> (\parsed -> (Just parsed, more)) <$> parseRValue v
          "empty" : "readers" : more -> Right (Nothing, more)
          _ -> Left ("invalid mvar line " <> line)
        (readers, afterReaders) <- parseWaiters False afterValue
        afterTakersWord <- expectWord "takers" afterReaders
        (takers, afterTakers) <- parseWaiters False afterTakersWord
        afterPuttersWord <- expectWord "putters" afterTakers
        (putters, final) <- parseWaiters True afterPuttersWord
        unless (null final) (Left ("trailing mvar tokens in " <> line))
        block report {rObjects = Map.insert key (RMVar value readers takers putters) (rObjects report)} rest
      "obj" : identity : "thread" : kind : values -> do
        key <- readNumber identity
        parsed <- traverse parseRValue values
        block report {rObjects = Map.insert key (RThread kind parsed) (rObjects report)} rest
      "obj" : identity : kind : _count : values -> do
        key <- readNumber identity
        parsed <- traverse parseRValue values
        block report {rObjects = Map.insert key (RPlain kind parsed) (rObjects report)} rest
      ["running", value] -> do
        parsed <- parseRValue value
        block report {rRunning = parsed} rest
      "queue" : values -> do
        parsed <- traverse parseRValue values
        block report {rQueue = parsed} rest
      ["stack", thread, "top", top] -> do
        parsedThread <- parseRValue thread
        parsedTop <- parseRValue top
        block report {rStacks = (parsedThread, parsedTop, []) : rStacks report} rest
      "frame" : identity : kind : _count : values -> do
        key <- readNumber identity
        parsed <- traverse parseRValue values
        case rStacks report of
          (thread, top, frames) : others -> block report {rStacks = (thread, top, frames <> [RStackFrame key kind parsed]) : others} rest
          [] -> Left "frame line before a stack line"
      ["global", _, value] -> do
        parsed <- parseRValue value
        block report {rGlobals = rGlobals report <> [parsed]} rest
      ["root", _, value] -> do
        parsed <- parseRValue value
        block report {rRoots = rRoots report <> [parsed]} rest
      ["stable", value] -> do
        parsed <- parseRValue value
        block report {rStable = rStable report <> [parsed]} rest
      "blackhole" : identity : _count : values -> do
        key <- readNumber identity
        parsed <- traverse parseRValue values
        let pairs [] = Right []
            pairs (thread : frame : more) = ((thread, frame) :) <$> pairs more
            pairs _ = Left "odd blackhole waiter list"
        waiters <- pairs parsed
        block report {rBlackholes = Map.insert key waiters (rBlackholes report)} rest
      ["static", slot, "thunk"] -> insertStatic slot RThunk
      ["static", slot, "ind", value] -> parseRValue value >>= insertStatic slot . RInd
      "static" : slot : "node" : values -> traverse parseRValue values >>= insertStatic slot . RNode
      "young" : values -> do
        parsed <- traverse parseRValue values
        block report {rYoung = rYoung report <> parsed} rest
      "violation" : message -> block report {rViolations = rViolations report <> [unwords message]} rest
      _ -> Left ("unexpected report line " <> line)
      where
        insertStatic slot state = do
          key <- readNumber slot
          block report {rStatics = Map.insert key state (rStatics report)} rest
        expectWord expected (token : more) | token == expected = Right more
        expectWord expected _ = Left ("expected " <> expected <> " in " <> line)

-- * Replay

-- | Run the script against the model and check every reported collection.
replay :: [Command] -> Map Int Report -> [String]
replay script reports = go (zip [0 ..] script) emptyModel <> extra
  where
    extra = ["report for command " <> show index <> " which is not in the script" | index <- Map.keys reports, index >= length script]
    go [] _ = []
    go ((index, command) : rest) model = case Map.lookup index reports of
      Nothing
        | mustCollect model command -> ("command " <> show index <> ": the command did not report a collection") : go rest (step model)
        | otherwise -> go rest (step model)
      Just report
        | collects model command ->
            let -- A full collection and a cycle free the values of the
                -- static thunks no code reaches, which the command marks
                -- in the model before the check.
                -- A collection is a pause of the running thread. The model
                -- of a reservation learns of its collection only here.
                checked = pause (step model)
                -- A local collection copies the local heap of one
                -- capability: the reserving capability at a reservation,
                -- and the running capability at an escape. An explicit or
                -- a full collection is a bridge collection.
                scope = case command of
                  _ | rCollected report == 2 || rBridge report -> Nothing
                  CReserve _ -> Just (mHeapIndex model)
                  CCollect -> Nothing
                  CCollectGeneration _ -> Nothing
                  CCycle -> Nothing
                  _ -> Just 0
                -- Under a gen2 limit, a reservation chooses its generation
                -- from the bytes of gen2 too.
                generations = case command of
                  CReserve _ | mGen2Limit model -> []
                  _ -> generationProblems (mCapabilities model > 1) (mGen1Limit model) (escapeCollection model command || mayCollect model command) command report
                problems = generations <> checkReport scope checked report
                -- The report says where each survivor lives. The model
                -- takes the ages for the next report, and the snapshot of
                -- a new cycle. A cycle marks the static thunks stale with
                -- the full trace, but the snapshot also scans the stacks
                -- that the trace does not keep. Through such a stack, the
                -- snapshot reaches a slot that this command marked stale,
                -- and the cycle keeps its value. Thus the snapshot reads
                -- the slots as they were before the command.
                --
                -- An earlier cycle can have marked a slot stale, but kept
                -- its value, because the snapshot reached the slot through
                -- such a stack or a claimed thunk. See 'keptStatics'.
                --
                -- The young objects at the snapshot are roots of the
                -- snapshot too: the objects that the report gives a young
                -- generation, and the young waiters of the MVars.
                young =
                  [VHeap identity | (identity, age) <- Map.toList (rAges report), age < 2, Map.member identity (mHeap checked)]
                    <> concatMap (youngValue checked) (rYoung report)
                live = snapshotLiveness young checked {mStaticThunks = keptStatics checked report (mStaticThunks model)}
                reported = Map.keysSet (rAges report)
                deadNow = Set.fromList [identity | (identity, age) <- Map.toList (rAges report), age == 2, not (Set.member identity (liveHeap live)), not (Set.member identity (liveInds live))]
                snapshot
                  | rCycleStart report = Just deadNow
                  | rFinish report = Nothing
                  | otherwise = mSnapshotDead model
                -- A name the driver dropped stays dropped: its referent
                -- was unmarked at the end of a cycle.
                settledStable = zipWith (\value actual -> if actual == RNull then VNull else value) (mStable checked) (rStable report)
                settled = checked {mAges = Map.restrictKeys (rAges report) reported, mSnapshotDead = snapshot, mStable = settledStable}
             in map (\p -> "command " <> show index <> ": " <> p) problems <> go rest settled
        | otherwise -> ("command " <> show index <> ": collection at a command that cannot collect") : go rest (step model)
      where
        step before =
          let after = applyCommand command before
           in if mFailed after && not (mFailed before) then error ("command " <> show index <> " fails its precondition: " <> renderCommand command) else after {mUnwound = Set.empty, mPossiblyClaimed = Set.empty}
    collects _ (CReserve _) = True
    collects model command = mustCollect model command || freezesRaise model command || mayCollect model command
    -- A raise that updates a claimed thunk allocates the raise closure. A
    -- frame push charges a new stack chunk to the nursery, so the
    -- reservation can be gone, and the allocation then collects, as a
    -- reservation does.
    freezesRaise model command = raiseValues (applyCommand command model) > raiseValues model
    raiseValues model = length [() | Ind (VRaise _) <- Map.elems (mHeap model)]
    mustCollect _ CCollect = True
    mustCollect _ (CCollectGeneration _) = True
    mustCollect _ CCycle = True
    mustCollect model (CPromote identity _) = maybe False pCollects (promotionOf model identity)
    mustCollect model command
      | escapeCollection model command = True
    mustCollect _ _ = False
    isPromote CPromote {} = True
    isPromote _ = False
    escapeCollection model command = mEscapeCollected (applyCommand command model {mEscapeCollected = False})
    -- A promotion that reaches a raise closure collects when the closure
    -- is young. The model does not know the age of the closure, so it
    -- accepts a collection, as at a reservation.
    mayCollect model (CPromote identity _) = maybe False pMayCollect (promotionOf model identity)
    mayCollect model command = mEscapeMayCollect (applyCommand command model {mEscapeMayCollect = False})
    -- With several capabilities, a bridge collection copies gen1 too: an
    -- explicit collection, and a reservation that empties every nursery.
    -- Otherwise a promoted nursery survivor could name a gen1 object of
    -- another capability.
    generationProblems several gen1Limit escaped command report = case command of
      CCollectGeneration generation
        | rCollected report /= bridged generation -> ["collected generation " <> show (rCollected report) <> " instead of " <> show (bridged generation)]
      CCollectGeneration _ -> []
      CCollect
        | rCollected report /= bridged 0 -> ["a minor collection collected generation " <> show (rCollected report) <> " instead of " <> show (bridged 0)]
      CCollect -> []
      CCycle
        | rCollected report /= 1 -> ["cycle collected generation " <> show (rCollected report) <> " instead of 1"]
      CCycle -> []
      -- An escape collection moves the young graph of the value into gen2
      -- and keeps the other survivors local. It copies gen1 only when that
      -- graph reaches gen1, so it collects the nursery or gen1.
      CPromote {}
        | rCollected report > 1 -> ["a promotion collected generation " <> show (rCollected report) <> " instead of 0 or 1"]
      CPromote {} -> []
      _
        | escaped || isPromote command,
          rCollected report > 1 ->
            ["a promotion collected generation " <> show (rCollected report) <> " instead of 0 or 1"]
        | escaped || isPromote command -> []
      _
        | rBridge report,
          rCollected report /= bridged 0 ->
            ["a bridge reservation collected generation " <> show (rCollected report) <> " instead of " <> show (bridged 0)]
        | rBridge report -> []
        | rCollected report > (if gen1Limit then 1 else 0) -> ["a reservation collected generation " <> show (rCollected report)]
        | otherwise -> []
      where
        bridged :: Int -> Int
        bridged generation = if several then max 1 generation else generation

-- | The model value of a reported value that a young waiter names. A
-- value that the model does not know gives nothing.
youngValue :: Model -> RValue -> [Value]
youngValue model value = case value of
  RHeap identity | Map.member identity (mHeap model) -> [VHeap identity]
  RFrame fid | Map.member fid (mFrames model) -> [VFrame fid]
  RStatic slot -> [VStatic slot]
  RTagged _ inner -> youngValue model inner
  _ -> []

matchesValue :: Value -> RValue -> Bool
matchesValue VNull RNull = True
matchesValue (VHeap expected) (RHeap actual) = expected == actual
matchesValue (VFrame expected) (RFrame actual) = expected == actual
matchesValue (VStatic expected) (RStatic actual) = expected == actual
matchesValue (VWord expected) (RWord actual) = expected == actual
matchesValue (VDecoy _) (RWord _) = True
matchesValue (VRaise _) (RHeap 0) = True
matchesValue (VTagged tag expected) (RTagged tag' actual) = tag == tag' && matchesValue expected actual
matchesValue _ _ = False

checkValues :: String -> [Value] -> [RValue] -> [String]
checkValues what expected actual
  | length expected /= length actual = [what <> ": expected " <> show expected <> " but the driver reported " <> show actual]
  | and (zipWith matchesValue expected actual) = []
  | otherwise = [what <> ": expected " <> show expected <> " but the driver reported " <> show actual]

-- | The static thunks, where each stale slot that keeps its value in the
-- report is evaluated. The model marks a slot stale when no path that is
-- certainly live reaches it, but a path that is only possibly live can keep
-- the value.
keptStatics :: Model -> Report -> [StaticThunk] -> [StaticThunk]
keptStatics model report = zipWith kept [0 ..]
  where
    kept slot (SStale value)
      | Just (RInd actual) <- Map.lookup slot (rStatics report),
        matchesValue (resolve model value) actual =
          SInd value
    kept _ state = state

-- | Compare one reported collection with the model at the collection.
checkReport :: Maybe Int -> Model -> Report -> [String]
checkReport scope model report =
  map ("violation: " <>) (rViolations report)
    <> ageProblems
    <> objectProblems
    <> frameProblems
    <> schedulerProblems
    <> checkValues "globals" (map deep (mGlobals model)) (rGlobals report)
    <> checkValues "roots" (map deep (mRoots model)) (rRoots report)
    <> stableProblems
    <> blackholeProblems
    <> staticProblems
    <> snapshotProblems
  where
    live = liveness model
    possible = possibleLiveness model {mStaticThunks = keptStatics model report (mStaticThunks model)}
    collected = rCollected report
    full = collected == 2
    -- The driver follows every indirection when it reports a value.
    deep = resolve model
    -- An object of a collected generation moves up at least one generation
    -- and at most to gen2. An older object stays where it is. A local
    -- collection with several capabilities keeps a survivor of gen1 in
    -- gen1, because gen2 is global.
    ageProblems = concatMap ageProblem (Map.toList (rAges report))
    keepsLocal = isJust scope && mCapabilities model > 1
    ageProblem (identity, age)
      | Set.member identity (mPromoted model) = ["object " <> show identity <> " moved to generation " <> show age | age > 2]
      -- A thread record is in the global heap from its start.
      | Just only <- scope,
        before < 2,
        not (isThread identity),
        Map.findWithDefault 0 identity (mOwner model) /= only =
          ["object " <> show identity <> " of another local heap moved from generation " <> show before <> " to " <> show age | age /= before]
      | before <= collected = ["object " <> show identity <> " moved from generation " <> show before <> " to " <> show age | age < lowest || age > 2]
      | otherwise = ["object " <> show identity <> " of generation " <> show before <> " moved to " <> show age | age /= before]
      where
        before = Map.findWithDefault 0 identity (mAges model)
        lowest = if keepsLocal && before == 1 then 1 else min 2 (before + 1)
        isThread object = case Map.lookup object (mHeap model) of
          Just Thread {} -> True
          _ -> False
    expectedObject object = case object of
      Object kind pointers fields _ owner -> RPlain (if isJust owner then "blackhole" else if isThunk kind then "thunk" else kindName kind) (zipWith (\pointer field -> if pointer then rvalue (deep field) else rvalue field) pointers fields)
      Array elements _ -> RPlain "array" (map (rvalue . deep) elements)
      MVar (MVarState value readers takers putters) -> RMVar (rvalue . deep <$> value) (map rwaiter readers) (map rwaiter takers) (map rwaiter putters)
      Thread (ThreadState resume _) -> case resume of
        RNone -> RThread "none" [RNull, RNull]
        RApply function continuation -> RThread "apply" [rvalue (deep function), RFrame continuation]
        RContinue continuation value -> RThread "continue" ([RFrame continuation, RNull] <> maybe [] (pure . rvalue . deep) value)
        RRaise exception continuation -> RThread "raise" [rvalue (deep exception), RFrame continuation]
        REval target continuation -> RThread "eval" [rvalue (deep target), RFrame continuation]
      Ind _ -> error "an indirection is not an object"
    rwaiter waiter = RWaiter (RHeap (wThread waiter)) (RFrame (wFrame waiter)) (rvalue . deep <$> wValue waiter)
    rvalue value = case value of
      VNull -> RNull
      VHeap identity -> RHeap identity
      VFrame fid -> RFrame fid
      VStatic slot -> RStatic slot
      VWord word -> RWord word
      VDecoy _ -> ROld
      VTagged tag inner -> RTagged tag (rvalue inner)
      VRaise _ -> RHeap 0
    -- A decoy word may hold any value, so the comparison is by position.
    sameObject dropped expected actual = case (expected, actual) of
      (RPlain kind values, RPlain kind' values') -> kind == kind' && length values == length values' && and (zipWith3 sameField (dropped <> repeat False) values values')
      _ -> expected == actual
    sameField dropped expected actual = sameValue expected actual || (dropped && actual == RNull)
    sameValue ROld (RWord _) = True
    sameValue expected actual = expected == actual
    -- A claimed thunk can report null for each pointer field, because the
    -- collector can delete its free variables. Thus an object that only
    -- such a field reaches can survive or not.
    objectProblems =
      ["object " <> show identity <> " survived a full collection but is not live in the model" | full, identity <- Map.keys (rObjects report), not (Set.member identity (liveHeap possible))]
        <> ["object " <> show identity <> " survived a full collection but is an indirection the collection follows" | full, identity <- Map.keys (rAges report), Set.member identity (liveInds possible)]
        <> concat
          [ case Map.lookup identity (rObjects report) of
              Nothing
                | Set.member identity (liveHeap live) -> ["object " <> show identity <> " is live in the model but did not survive"]
                | otherwise -> []
              Just actual
                | sameObject (droppable object) expected actual -> []
                | otherwise -> ["object " <> show identity <> ": expected " <> show expected <> " but the driver reported " <> show actual]
          | identity <- Set.toList (liveHeap possible),
            let object = mHeap model Map.! identity
                expected = expectedObject object
          ]
    droppable object = case object of
      Object _ pointers _ _ (Just _) -> pointers
      _ -> []
    -- Every live thread with a frame has a stack in the report, and the
    -- frames of the stack are the frames of the model from the top down. A
    -- thread that ended has no stack, and a claim can keep its record.
    liveThreads = [(identity, thread) | identity <- Set.toList (liveHeap live), Just (Thread thread) <- [Map.lookup identity (mHeap model)], isJust (thTop thread)]
    frameProblems =
      concat
        [ case [(top, frames) | (RHeap owner, top, frames) <- rStacks report, owner == identity] of
            [] -> ["thread " <> show identity <> " is live in the model but has no stack in the report"]
            [(top, frames)] -> checkStack identity (thTop thread) top frames
            _ -> ["thread " <> show identity <> " has several stacks in the report"]
        | (identity, thread) <- liveThreads
        ]
        <> ["stack of thread " <> show thread <> " survived a full collection but the thread is not live" | full, (RHeap thread, _, _) <- rStacks report, not (Set.member thread (liveHeap possible))]
    checkStack identity top actualTop frames =
      let chain Nothing = []
          chain (Just fid) = fid : chain (fParent =<< Map.lookup fid (mFrames model))
          expectedChain = chain top
       in checkValues ("top of thread " <> show identity) [maybe VNull VFrame top] [actualTop]
            <> (if length expectedChain /= length frames then ["thread " <> show identity <> ": expected frames " <> show expectedChain <> " but the driver reported " <> show [fid | RStackFrame fid _ _ <- frames]] else concat (zipWith (checkFrame identity) expectedChain frames))
    checkFrame identity fid (RStackFrame actualFid actualKind actualFields) =
      let frame = mFrames model Map.! fid
          -- A stop frame has no parent field.
          expectedFields = [maybe VNull VFrame (fParent frame) | fKind frame /= FStop] <> zipWith (\pointer field -> if pointer then deep field else field) (fPointers frame) (fFields frame)
       in ["thread " <> show identity <> ": expected frame " <> show fid <> " but the driver reported " <> show actualFid | fid /= actualFid]
            <> ["frame " <> show fid <> ": expected kind " <> frameKindName (fKind frame) <> " but the driver reported " <> actualKind | frameKindName (fKind frame) /= actualKind]
            <> checkValues ("frame " <> show fid <> " fields") expectedFields actualFields
    schedulerProblems =
      checkValues "running thread" [VHeap (mRunning model)] [rRunning report]
        <> checkValues "run queue" (map VHeap (mQueue model)) (rQueue report)
    -- A name whose referent is dead in the model is weak either way: the
    -- model says null, and the driver may still hold the object while it
    -- floats.
    stableProblems
      | length (mStable model) /= length (rStable report) = ["stable names: expected " <> show (mStable model) <> " but the driver reported " <> show (rStable report)]
      | and (zipWith stableMatches (mStable model) (rStable report)) = []
      | otherwise = ["stable names: expected " <> show (mStable model) <> " but the driver reported " <> show (rStable report)]
    -- A name on a static object is dropped by a full collection or the
    -- end of a cycle when no code reached the object.
    stableMatches value actual = case deep value of
      VHeap identity | Set.member identity (liveHeap live) -> actual == RHeap identity
      VHeap identity | Set.member identity (liveHeap possible) -> actual == RNull || actual == RHeap identity
      VHeap _ | full -> actual == RNull
      VHeap identity -> actual == RNull || actual == RHeap identity
      VStatic slot | full || rFinish report -> actual == RNull || actual == RStatic slot
      -- A raise closure has no identity. Only the indirection that the
      -- raise made names it, so the closure is live when that indirection
      -- is live.
      VRaise _ | Just identity <- raiseIndirection value -> case () of
        _
          | Set.member identity (liveInds live) -> actual == RHeap 0
          | Set.member identity (liveInds possible) -> actual == RNull || actual == RHeap 0
          | full -> actual == RNull
          | otherwise -> actual == RNull || actual == RHeap 0
      other -> matchesValue other actual
    -- The last indirection of a chain, when it goes to a raise closure.
    raiseIndirection value = case untagValue value of
      VHeap identity | Just (Ind target) <- Map.lookup identity (mHeap model) -> case target of
        VRaise _ -> Just identity
        _ -> raiseIndirection target
      _ -> Nothing
    blackholeProblems =
      concat
        [ case Map.lookup thunk (rBlackholes report) of
            Nothing -> ["thunk " <> show thunk <> " has waiters in the model but not in the report"]
            Just actual -> checkValues ("waiters of thunk " <> show thunk) (concat [[VHeap (wThread waiter), VFrame (wFrame waiter)] | waiter <- waiters]) (concat [[thread, frame] | (thread, frame) <- actual])
        | (thunk, waiters) <- Map.toList (mBlackholes model)
        ]
        <> ["thunk " <> show thunk <> " has waiters in the report but not in the model" | thunk <- Map.keys (rBlackholes report), not (Map.member thunk (mBlackholes model))]
    staticProblems = concatMap thunkProblem (zip [0 ..] (mStaticThunks model)) <> concatMap nodeProblem (zip [0 ..] (mStaticNodes model))
    thunkProblem (slot, state) = case (state, Map.lookup slot (rStatics report)) of
      (_, Nothing) -> ["static " <> show slot <> " is missing from the report"]
      (SStale _, _) -> []
      (SThunk, Just RThunk) -> []
      (SInd value, Just (RInd actual)) -> checkValues ("static " <> show slot) [deep value] [actual]
      (_, Just actual) -> ["static " <> show slot <> ": expected " <> show state <> " but the driver reported " <> show actual]
    nodeProblem (node, fields) = case Map.lookup (staticThunkCount + node) (rStatics report) of
      Just (RNode actual) -> checkValues ("static node " <> show node) fields actual
      other -> ["static node " <> show node <> ": expected fields but the driver reported " <> show other]
    -- The end of a cycle frees the gen2 objects that were dead at its
    -- snapshot. A full collection gives the cycle up and frees everything
    -- dead, which the object check covers.
    snapshotProblems = case mSnapshotDead model of
      Just dead | rFinish report && not full -> ["object " <> show identity <> " was dead at the snapshot of the cycle but survived its end" | identity <- Set.toList dead, Map.member identity (rAges report)]
      _ -> []

-- * Generation

-- | Knobs that shape one script. Each script draws its own profile, so the
-- suite covers sparse and dense heaps, pointer-heavy and word-heavy objects,
-- deep and flat stacks, one thread and many, and frequent and rare
-- collections.
data Profile = Profile
  { pBlockMax :: Int,
    pFieldMax :: Int,
    pArrayMax :: Int,
    pPointerPercent :: Int,
    pNullPercent :: Int,
    pStaticPercent :: Int,
    pDecoyPercent :: Int,
    pArrayWeight :: Int,
    pThunkWeight :: Int,
    pMVarWeight :: Int,
    pOpsMax :: Int,
    pCollectPercent :: Int,
    pEpochMax :: Int,
    pFillPercent :: Int,
    -- | How often a root slot is pointed at a fresh object of the block.
    pRootPercent :: Int,
    -- | The weight of the stack operations among the operations.
    pStackWeight :: Int,
    -- | The weight of the thread operations among the operations.
    pThreadWeight :: Int,
    -- | The largest number of payload words of a pushed frame.
    pFrameMax :: Int,
    -- | The weight of a descent of several frames across chunks.
    pDescentWeight :: Int,
    -- | How often a heap or a static reference in a field, an element, a
    -- root, or a frame carries a pointer tag.
    pTagPercent :: Int,
    -- | The weight of a local collection among the collections at the end of
    -- an epoch.
    pLocalWeight :: Int
  }

-- | A profile with every knob drawn at random.
genRandomProfile :: Gen Profile
genRandomProfile =
  Profile
    <$> Gen.element [1, 2, 4, 8, 16, 32, 64, 128]
    <*> Gen.element [0, 1, 2, 3, 6]
    <*> Gen.element [0, 1, 2, 4, 8, 32]
    <*> Gen.element [0, 25, 50, 75, 100]
    <*> Gen.element [0, 10, 30, 60]
    <*> Gen.element [0, 10, 30]
    <*> Gen.element [0, 20]
    <*> Gen.element [0, 1, 3]
    <*> Gen.element [0, 1, 3]
    <*> Gen.element [0, 1, 2]
    <*> Gen.element [0, 4, 8, 16, 32]
    <*> Gen.element [0, 30, 60, 100]
    <*> Gen.element [1, 2, 4, 6]
    <*> Gen.element [0, 30, 100]
    <*> Gen.element [0, 30, 70]
    <*> Gen.element [0, 1, 3, 6]
    <*> Gen.element [0, 1, 3, 6]
    <*> Gen.element [0, 2, 8, 200]
    <*> Gen.element [0, 1, 3]
    <*> Gen.element [0, 30, 100]
    <*> Gen.element [1, 6, 30]

-- | The named profiles of the focused tests, with their weights. Each one
-- starves nothing but weights one corner of the collector: deep stacks, many
-- threads, the static objects, the gen2 cycle, or the collections of one
-- local heap. A script has local collections only when it has several
-- capabilities, so the last profile has a larger weight.
focusedProfiles :: [(String, Int, Profile)]
focusedProfiles =
  [ ("deep stacks", 1, base {pStackWeight = 12, pFrameMax = 200, pDescentWeight = 6, pOpsMax = 32, pThreadWeight = 1, pCollectPercent = 100}),
    ("threads", 1, base {pThreadWeight = 12, pMVarWeight = 3, pStackWeight = 4, pThunkWeight = 3, pOpsMax = 32}),
    ("statics", 1, base {pStaticPercent = 60, pThunkWeight = 3, pOpsMax = 16}),
    ("cycles", 1, base {pCollectPercent = 100, pOpsMax = 16, pStackWeight = 4, pThreadWeight = 2, pEpochMax = 6}),
    ("local collections", 4, base {pCollectPercent = 100, pFillPercent = 100, pRootPercent = 60, pLocalWeight = 60, pEpochMax = 12, pOpsMax = 8})
  ]
  where
    base =
      Profile
        { pBlockMax = 8,
          pFieldMax = 2,
          pArrayMax = 4,
          pPointerPercent = 75,
          pNullPercent = 10,
          pStaticPercent = 10,
          pDecoyPercent = 0,
          pArrayWeight = 1,
          pThunkWeight = 1,
          pMVarWeight = 1,
          pOpsMax = 16,
          pCollectPercent = 60,
          pEpochMax = 4,
          pFillPercent = 30,
          pRootPercent = 30,
          pStackWeight = 3,
          pThreadWeight = 3,
          pFrameMax = 8,
          pDescentWeight = 1,
          pTagPercent = 20,
          pLocalWeight = 1
        }

genProfile :: Gen Profile
genProfile = Gen.frequency ((3, genRandomProfile) : [(weight, pure profile) | (_, weight, profile) <- focusedProfiles])

percent :: Int -> Gen Bool
percent p = (< p) <$> Gen.int (Range.constant 0 99)

-- | A weighted choice that drops alternatives with weight zero. Hedgehog's
-- 'Gen.frequency' can select a zero-weight alternative while it shrinks.
weighted :: [(Int, Gen a)] -> Gen a
weighted alternatives = Gen.frequency [(weight, gen) | (weight, gen) <- alternatives, weight > 0]

elementOr :: a -> [a] -> Gen a
elementOr fallback [] = pure fallback
elementOr _ list = Gen.element list

genScript :: Gen [Command]
genScript = do
  profile <- genProfile
  globals <- Gen.int (Range.linear 0 8)
  roots <- Gen.int (Range.linear 0 8)
  spaceWords <- Gen.element [16, 32, 64, 256, 1024, 8192]
  srtCount <- Gen.int (Range.linear 0 4)
  srts <- forM [0 .. srtCount - 1] $ \index ->
    CSrt index
      <$> Gen.list (Range.linear 0 3) (Gen.int (Range.constant 0 (staticRootedCount - 1)))
      <*> Gen.list (Range.linear 0 3) (Gen.int (Range.constant 0 (srtCount - 1)))
  staticSrts <- forM [0 .. staticRootedCount - 1] $ \slot -> CSSrt slot <$> genSrt srtCount
  current <- CCurrentSrt <$> genSrt srtCount
  -- A small mark slice spreads a gen2 cycle over several collections.
  slice <- Gen.element [0, 64, 256, 4096]
  capabilities <- Gen.element [1, 1, 2, 3, 4]
  -- With a small limit, the local collections of a script often move the old
  -- objects of gen1 into gen2. With zero, each of them does.
  gen1Limit <- Gen.element [Nothing, Just 0, Just 0, Just 64, Just 256, Just 4096]
  -- With zero, a gen2 cycle fills the free slots of old segments. The gen2 of
  -- a script does not reach the default limit, so it then takes new segments.
  sparseLimits <- Gen.element [[], [CSparseLimit 0]]
  let limits = [CGen1Limit bytes | capabilities > 1, Just bytes <- [gen1Limit]] <> sparseLimits
      setup = [CMachine globals roots (8 * spaceWords) slice] <> [CCapabilities capabilities | capabilities > 1] <> limits <> srts <> staticSrts <> [current, CPush 1 FSStop]
  epochCount <- Gen.int (Range.constant 1 (pEpochMax profile))
  epochs <- genEpochs profile (applyCommands setup emptyModel) epochCount
  pure (setup <> epochs)

genSrt :: Int -> Gen (Maybe Int)
genSrt 0 = pure Nothing
genSrt count = weighted [(1, pure Nothing), (2, Just <$> Gen.int (Range.constant 0 (count - 1)))]

genEpochs :: Profile -> Model -> Int -> Gen [Command]
genEpochs _ _ 0 = pure []
genEpochs profile model count = do
  (commands, next) <- genEpoch profile model
  rest <- genEpochs profile next (count - 1)
  pure (commands <> rest)

data Shape = ShapeObject Kind [Bool] | ShapeArray Int | ShapeMVar

-- | The smallest element count of a large array: with its two header words
-- it reaches the large object bound of 32 KiB less the pinned block header.
largeArrayElements :: Int
largeArrayElements = 4094

isLargeShape :: Shape -> Bool
isLargeShape (ShapeArray count) = count >= largeArrayElements
isLargeShape _ = False

shapeWords :: Shape -> Int
shapeWords (ShapeObject kind pointers)
  | kind == KThunk = 2 + length pointers
  | kind == KOwnerless = 1 + max 1 (length pointers)
  | kind == KPartial = 2 + length pointers
  | otherwise = 1 + length pointers
shapeWords (ShapeArray count) = 2 + count
shapeWords ShapeMVar = recordWords

genShape :: Profile -> Gen Shape
genShape profile =
  weighted
    [ (3, object KNode),
      (1, object KClosure),
      (pThunkWeight profile + 1, Gen.element [KThunk, KOwnerless] >>= object),
      (1, object KPartial),
      (pArrayWeight profile, ShapeArray <$> arrayLength),
      (pMVarWeight profile, pure ShapeMVar)
    ]
  where
    -- One array in thirty-two is large: it gets regions of its own, a
    -- card for each run of elements, and the ages of a pinned block.
    arrayLength = Gen.frequency [(31, Gen.int (Range.linear 0 (pArrayMax profile))), (1, Gen.int (Range.constant largeArrayElements (largeArrayElements + 300)))]
    object kind = do
      count <- Gen.int (Range.linear 0 (pFieldMax profile))
      ShapeObject kind <$> replicateM count (percent (pPointerPercent profile))

-- | The objects and static slots that later commands may name. Heap objects
-- are the live set, so no command resurrects garbage. An object that a
-- promotion copied is left out: the copy and the original are two objects
-- of one identity, and a new reference to one of them could keep it alive
-- while only the other is live in the model. Static slots exclude
-- stale slots, because the collector reads through the invalid target of
-- any static object that becomes live again.
data Pool = Pool
  { poolHeap :: [Id],
    poolStatics :: [Int],
    poolSrts :: [Int],
    -- | The heap objects of the pool that are thunks. See 'genPointer'.
    poolThunks :: Set Id
  }

-- | The pool of the current model state.
-- | The pool of the objects that a capability may name. With several
-- capabilities, an object names only objects of its own local heap, and a
-- thread, which runs on the first capability, names only objects of that
-- local heap. Thus no local heap is reachable from another one, as the
-- runtime requires.
poolOwnedBy :: Int -> Model -> Pool
poolOwnedBy owner model
  | mCapabilities model < 2 = pool
  | otherwise = pool {poolHeap = [identity | identity <- poolHeap pool, Map.findWithDefault 0 identity (mOwner model) == owner]}
  where
    pool = poolOf model

poolOf :: Model -> Pool
poolOf model =
  -- A command that can collect is a pause, and the pause claims the thunk
  -- of each update frame that no pause processed. The collector can then
  -- delete the free variables of the thunk. The generator does not know
  -- which command collects, so the pool uses the liveness after a pause.
  let live = mutatorLiveness (pause model)
      stale = taintedStatics model
      usableSrts = [index | index <- Map.keys (mSrts model), Set.null (Set.intersection stale (srtClosure model index))]
      values = [identity | identity <- Set.toList (liveHeap live), isValue (mHeap model Map.! identity), not (Set.member identity (mPromoted model)), not (Set.member identity (mUnwound model))]
      isValue Thread {} = False
      isValue _ = True
      thunks = Set.fromList [identity | identity <- values, Object (isThunk -> True) _ _ _ _ <- [mHeap model Map.! identity]]
   in Pool values [slot | slot <- [0 .. staticCount - 1], not (Set.member slot stale)] usableSrts thunks

genEpoch :: Profile -> Model -> Gen ([Command], Model)
genEpoch profile start = do
  let pool0 = poolOf start
  blockCount <- Gen.int (Range.constant 0 (pBlockMax profile))
  let identities = [mNextId start .. mNextId start + blockCount - 1]
  shapes <- replicateM blockCount (genShape profile)
  srts <- replicateM blockCount (elementOr Nothing (Nothing : map Just (poolSrts pool0)))
  -- The runtime gives a large array regions outside the nursery without a
  -- collection, so the reservation of the block covers the small objects
  -- alone.
  -- The objects of the block can go to the nursery of another capability.
  -- Their fields then name only objects of that local heap.
  heap <- Gen.int (Range.constant 0 (mCapabilities start - 1))
  let newCommands = zipWith3 newCommand identities shapes srts
      blockWords = sum [shapeWords shape | shape <- shapes, not (isLargeShape shape)]
      afterBlock = applyCommands ([CHeap heap | heap /= 0] <> newCommands <> [CHeap 0 | heap /= 0]) start
      pool = poolOwnedBy heap afterBlock
  fill <- do
    wanted <- percent (pFillPercent profile)
    if wanted
      then do
        keep <- Gen.choice [pure blockWords, pure (blockWords + 1), pure (max 0 (blockWords - 1)), Gen.int (Range.linear 0 64)]
        pure [CFill keep]
      else pure []
  initial <- concat <$> forM (zip identities shapes) (genInitial profile pool)
  rooting <-
    if null identities
      then pure []
      else
        concat
          <$> forM
            ([CGlobal index | index <- [0 .. length (mGlobals start) - 1]] <> [CRoot index | index <- [0 .. length (mRoots start) - 1]])
            ( \slot -> do
                wanted <- percent (pRootPercent profile)
                if wanted then (\identity -> [slot (VHeap identity)]) <$> Gen.element identities else pure []
            )
  let afterInitial = applyCommands (initial <> rooting) afterBlock
  opCount <- Gen.int (Range.constant 0 (pOpsMax profile))
  (ops, afterOps) <- genOps profile afterInitial opCount
  collect <- percent (pCollectPercent profile)
  -- A collection the script asks for names the oldest generation to copy,
  -- leaves the choice to a reservation that does not fit, or starts a gen2
  -- cycle after a gen1 collection.
  -- A reservation in a full nursery is the only local collection.
  collectCommands <-
    Gen.frequency
      [ (1, pure [CCollect]),
        (3, (\generation -> [CCollectGeneration generation]) <$> Gen.int (Range.constant 0 2)),
        (2, pure [CCycle]),
        (pLocalWeight profile, pure [CHeap heap, CFill 0, CReserve 1, CHeap 0])
      ]
  let final = if collect then applyCommands collectCommands afterOps else afterOps
      opWords = sum (zipWith commandWordsAt (scanl (flip applyCommand) afterInitial ops) ops)
  -- The operations reserve their words in the first nursery.
  let allocation
        | heap == 0 = fill <> [CReserve (blockWords + opWords)] <> newCommands
        | otherwise = [CHeap heap] <> fill <> [CReserve blockWords, CHeap 0, CReserve opWords, CHeap heap] <> newCommands <> [CHeap 0]
  pure (allocation <> initial <> rooting <> ops <> (if collect then collectCommands else []), final)
  where
    newCommand identity (ShapeObject kind pointers) srt = CNew identity kind pointers srt
    newCommand identity (ShapeArray count) srt = CArray identity count srt
    newCommand identity ShapeMVar _ = CMVar identity

-- | The values a command stores into a field, an element, a root, a
-- global, or a frame.
commandValues :: Command -> [Value]
commandValues command = case command of
  CSet _ _ value -> [value]
  CSSet _ _ value -> [value]
  CGlobal _ value -> [value]
  CRoot _ value -> [value]
  CPush _ (FSNormal _ _ values) -> values
  CPush _ (FSForward _ _ values) -> values
  _ -> []

-- | The words an operation can take from the reservation of its epoch, in
-- the model before the operation. A raise updates each claimed thunk that
-- it unwinds with an AP_STACK thunk. An operation that schedules can raise
-- in the thread it selects. Each update frame is unwound once, so the
-- update frames of the model bound these updates.
commandWordsAt :: Model -> Command -> Int
commandWordsAt model command = commandWords command + if raises then apStackWords * updateFrames else 0
  where
    raises = case command of
      CRaise _ -> True
      CYield -> True
      CEnter {} -> True
      CBlock _ -> True
      CTake _ -> True
      CRead _ -> True
      CPut {} -> True
      _ -> False
    updateFrames = length [() | Frame {fKind = FUpdate} <- Map.elems (mFrames model)]

-- | The words of an AP_STACK thunk with no frames.
apStackWords :: Int
apStackWords = 6

-- | The words an operation can take from the reservation of its epoch.
commandWords :: Command -> Int
commandWords command = case command of
  CStable _ -> stableNameWords
  CWeak {} -> weakWords
  CLiveWeak {} -> weakWords
  CFork {} -> threadWords
  CBlock _ -> blackholeWaiterWords
  CTake _ -> mvarWaiterWords
  CRead _ -> mvarWaiterWords
  CPut {} -> mvarWaiterWords
  _ -> 0

-- | The static slots that lead to a stale slot: the stale slots themselves,
-- static nodes with a field that names one, evaluated static thunks whose
-- target names one, and static objects whose reference table names one. The
-- collector reads the invalid target of a stale slot when any of them becomes
-- live, so no script names them again.
taintedStatics :: Model -> Set Int
taintedStatics model = grow (Set.fromList [slot | (slot, SStale _) <- zip [0 ..] (mStaticThunks model)])
  where
    grow tainted =
      let next = Set.union tainted (Set.fromList [slot | slot <- [0 .. staticRootedCount - 1], leads tainted slot])
       in if next == tainted then tainted else grow next
    leads tainted slot = any (`Set.member` tainted) (edges slot)
    edges slot
      | slot < staticThunkCount = case mStaticThunks model !! slot of
          SThunk -> srtStatics (mStaticThunkSrts model !! slot)
          SInd target -> [target' | VStatic target' <- [untagValue target]]
          _ -> []
      | otherwise =
          let node = slot - staticThunkCount
           in [target | VStatic target <- map untagValue (mStaticNodes model !! node)] <> srtStatics (mStaticNodeSrts model !! node)
    srtStatics = maybe [] (Set.toList . srtClosure model)

srtClosure :: Model -> Int -> Set Int
srtClosure model = go Set.empty Set.empty . pure
  where
    go _ statics [] = statics
    go seen statics (index : rest)
      | Set.member index seen = go seen statics rest
      | otherwise =
          let (objects, children) = fromMaybe ([], []) (Map.lookup index (mSrts model))
           in go (Set.insert index seen) (Set.union statics (Set.fromList objects)) (children <> rest)

genPointer :: Profile -> Pool -> Gen Value
genPointer profile pool =
  weighted
    [ (max 1 (pNullPercent profile), pure VNull),
      (pStaticPercent profile, VStatic <$> elementOr 0 (poolStatics pool)),
      (if null (poolHeap pool) then 0 else 100, VHeap <$> Gen.element (poolHeap pool))
    ]
    >>= tagUnlessThunk
  where
    -- A pointer tag is the constructor index or the arity of a value in
    -- weak-head normal form, so a pointer to a heap thunk has no tag. A
    -- promotion by a copy makes an unclaimed thunk an indirection to its
    -- copy, and a collection that follows the indirection takes the tag
    -- of its field, which is zero.
    tagUnlessThunk value@(VHeap identity)
      | Set.member identity (poolThunks pool) = pure value
    tagUnlessThunk value = tagValue profile value

-- | Give a heap or a static reference a pointer tag of one to seven, as
-- often as the profile says. Null takes no tag.
tagValue :: Profile -> Value -> Gen Value
tagValue profile value = case value of
  VNull -> pure value
  _ -> do
    tagged <- percent (pTagPercent profile)
    if tagged then VTagged <$> Gen.int (Range.constant 1 7) <*> pure value else pure value

-- | A pointer to an object, for slots that must not hold null.
genTarget :: Profile -> Pool -> (Value -> Bool) -> Gen (Maybe Value)
genTarget profile pool allowed = do
  let heapChoices = [VHeap identity | identity <- poolHeap pool, allowed (VHeap identity)]
      staticChoices = [VStatic slot | slot <- poolStatics pool, allowed (VStatic slot)]
  if null heapChoices && null staticChoices
    then pure Nothing
    else
      Just
        <$> weighted
          [ (if null heapChoices then 0 else 100, Gen.element heapChoices),
            (if null staticChoices then 0 else max 1 (pStaticPercent profile), Gen.element staticChoices)
          ]

genWord :: Profile -> Pool -> Gen Value
genWord profile pool = do
  decoy <- percent (pDecoyPercent profile)
  if decoy && not (null (poolHeap pool))
    then VDecoy <$> Gen.element (poolHeap pool)
    else
      VWord
        <$> Gen.choice
          [ pure 0,
            fromIntegral <$> Gen.int (Range.linear 0 1000),
            Gen.word64 Range.constantBounded,
            -- A word that looks like a heap address: aligned and in a typical
            -- allocation range on both supported platforms.
            (\high low -> (high `shiftL` 32) .|. (low `shiftL` 3)) <$> Gen.element [0x1, 0x6, 0x7f, 0x5555] <*> Gen.word64 (Range.constant 0 0x1fffffff)
          ]

genInitial :: Profile -> Pool -> (Id, Shape) -> Gen [Command]
genInitial profile pool (identity, shape) = case shape of
  ShapeObject _ pointers -> concat <$> forM (zip [0 ..] pointers) field
  ShapeArray count -> concat <$> forM (arrayIndices count) element
  ShapeMVar -> pure []
  where
    -- A large array gets a store into a sample of its cards, not into each
    -- element: the operations of the epoch reach the other elements.
    arrayIndices count
      | count <= 64 = [0 .. count - 1]
      | otherwise = [0, 97 .. count - 1] <> [count - 1]
    field (index, True) = element index
    field (index, False) = do
      value <- genWord profile pool
      pure [CSet identity index value | value /= VWord 0]
    element index = do
      value <- genPointer profile pool
      pure [CSet identity index value | value /= VNull]

genOps :: Profile -> Model -> Int -> Gen ([Command], Model)
genOps _ model 0 = pure ([], model)
genOps profile model count = do
  commands <- genOp profile model
  let next = applyCommands commands model
  (rest, final) <- genOps profile next (count - 1)
  pure (commands <> rest, final)

-- | The frames of the running thread from its top down.
runningChain :: Model -> [(Fid, Frame)]
runningChain model = go (runningTop model)
  where
    go Nothing = []
    go (Just fid) = case Map.lookup fid (mFrames model) of
      Just frame -> (fid, frame) : go (fParent frame)
      Nothing -> []

-- | One change to the heap, the stacks, or the threads. Only mutable
-- objects change: arrays, thunks through their update frames, static
-- thunks, static nodes, and root slots.
genOp :: Profile -> Model -> Gen [Command]
genOp profile model = do
  let choices = [(weight, gen) | (weight, Just gen) <- options, weight > 0]
  commands <- if null choices then pure [] else weighted choices
  -- The preconditions above cover the common cases. The model decides the
  -- rest: an operation the runtime would refuse is dropped.
  pure (if mFailed (applyCommands commands model) then [] else commands)
  where
    pool = poolOwnedBy 0 model
    object identity = Map.lookup identity (mHeap model)
    chain = runningChain model
    topKind = case chain of
      (_, frame) : _ -> Just (fKind frame)
      [] -> Nothing
    -- The frame a continue with no value enters: it must not be an update
    -- frame, which needs the result of its thunk.
    entersPlain = case runningTop model >>= (`enteredFrame` model) of
      Just entered -> case fKind <$> Map.lookup entered (mFrames model) of
        Just FUpdate -> False
        Just FStop -> runnable
        Just _ -> True
        Nothing -> False
      Nothing -> False
    plainThunks = [identity | identity <- poolHeap pool, not (Set.member identity (mEntered model)), Just (Object (isThunk -> True) _ _ _ Nothing) <- [object identity]]
    blackholed = [identity | identity <- poolHeap pool, Just (Object (isThunk -> True) _ _ _ (Just owner)) <- [object identity], owner /= mRunning model]
    arrays = [(identity, length elements) | identity <- poolHeap pool, Just (Array elements _) <- [object identity], not (null elements)]
    mvars = [identity | identity <- poolHeap pool, Just MVar {} <- [object identity]]
    blockedMVars = [identity | identity <- poolHeap pool, Just (MVar (MVarState Nothing readers takers _)) <- [object identity], not (null readers && null takers)]
    -- A name on an object whose value another name resolves to would be
    -- the same name in the runtime, so the generator names each value once.
    unnamed = [identity | identity <- poolHeap pool, VHeap identity `notElem` map (resolve model) (mStable model), not (Set.member identity (mPromoted model))]
    -- The driver does not know the copy of an object that a promotion copied.
    unpromoted = [identity | identity <- poolHeap pool, not (Set.member identity (mPromoted model))]
    mutableKeys = filter (isMutable model) unpromoted
    promotable = [identity | identity <- poolHeap pool, isJust (promotionOf model identity)]
    staticThunks = [slot | (slot, SThunk) <- zip [0 ..] (mStaticThunks model), slot `elem` poolStatics pool]
    staticNodes = [slot | slot <- [staticThunkCount .. staticRootedCount - 1], slot `elem` poolStatics pool]
    runnable = not (null (mQueue model))
    hasCatch = any ((== FCatch) . fKind . snd) (drop 1 chain) || any ((== FCatch) . fKind . snd) chain
    withTarget build = do
      target <- genTarget profile pool (const True)
      pure (maybe [] (pure . build) target)
    nonEmpty list gen = if null list then Nothing else Just gen
    whenever condition gen = if condition then Just gen else Nothing
    fid = mNextFid model
    nextId = mNextId model
    -- A continue with a value into the top frame: the result of a thunk
    -- for an update frame, a plain value for any other.
    enterTop = case chain of
      (top, _) : _ -> Just $ do
        target <- genTarget profile pool (const True)
        case target of
          Just value -> pure [CEnter top (Just value)]
          Nothing -> pure []
      [] -> Nothing
    options =
      [ ( 2,
          nonEmpty arrays $ do
            (identity, count) <- Gen.element arrays
            index <- Gen.int (Range.constant 0 (count - 1))
            value <- genPointer profile pool
            pure [CSet identity index value]
        ),
        ( 1,
          nonEmpty staticThunks $ do
            slot <- Gen.element staticThunks
            target <- genTarget profile pool (const True)
            pure (maybe [] (pure . CSUpdate slot) target)
        ),
        ( 1,
          nonEmpty staticNodes $ do
            slot <- Gen.element staticNodes
            index <- Gen.int (Range.constant 0 (staticNodeFields - 1))
            value <- weighted [(1, pure VNull), (3, VStatic <$> elementOr 0 (poolStatics pool))] >>= tagValue profile
            pure [CSSet slot index value]
        ),
        ( 1,
          nonEmpty (mGlobals model) $ do
            index <- Gen.int (Range.constant 0 (length (mGlobals model) - 1))
            value <- genPointer profile pool
            pure [CGlobal index value]
        ),
        ( 1,
          nonEmpty (mRoots model) $ do
            index <- Gen.int (Range.constant 0 (length (mRoots model) - 1))
            value <- genPointer profile pool
            pure [CRoot index value]
        ),
        (1, nonEmpty unnamed (CStable . VHeap <$> Gen.element unnamed <&> pure)),
        ( 1,
          nonEmpty unpromoted $ do
            key <- Gen.element unpromoted
            value <- Gen.element unpromoted
            finalizer <- Gen.element unpromoted
            pure [CWeak key value finalizer]
        ),
        ( 2,
          nonEmpty mutableKeys $ do
            key <- Gen.element mutableKeys
            value <- Gen.element unpromoted
            finalizer <- Gen.element unpromoted
            pure [CLiveWeak key value finalizer]
        ),
        ( 3,
          nonEmpty (if null (mGlobals model) then [] else promotable) $ do
            identity <- Gen.element promotable
            index <- Gen.int (Range.constant 0 (length (mGlobals model) - 1))
            pure [CPromote identity index]
        ),
        ( 1,
          Just $ do
            srt <- elementOr Nothing (Nothing : map Just (poolSrts pool))
            pure [CCurrentSrt srt]
        ),
        -- Stack operations.
        ( pStackWeight profile,
          whenever (isJust topKind) $ do
            count <- Gen.int (Range.linear 0 (pFrameMax profile))
            pointers <- replicateM count (percent (pPointerPercent profile))
            values <- forM pointers $ \pointer -> if pointer then genPointer profile pool else genWord profile pool
            srt <- elementOr Nothing (Nothing : map Just (poolSrts pool))
            forward <- percent 20
            pure [CPush fid ((if forward then FSForward else FSNormal) pointers srt values)]
        ),
        ( pDescentWeight profile,
          whenever (isJust topKind) $ do
            depth <- Gen.int (Range.linear 2 12)
            payload <- Gen.int (Range.linear 100 250)
            pure [CPush (fid + offset) (FSNormal (replicate payload False) Nothing (replicate payload (VWord (fromIntegral offset)))) | offset <- [0 .. depth - 1]]
        ),
        -- A churn: a descent of several chunks, then pops below where it
        -- started. The pops cross the chunks a gen2 cycle scanned and
        -- deferred. An entry pops every frame above the entered frame, so
        -- the pops stop above the first update or stop frame. Compiled code
        -- never pops an update frame without the update of its thunk.
        ( pDescentWeight profile,
          whenever (isJust topKind) $ do
            depth <- Gen.int (Range.linear 2 8)
            payload <- Gen.int (Range.linear 100 250)
            extra <- Gen.int (Range.linear 0 (max 0 (length chain - 2)))
            let pushes = [CPush (fid + offset) (FSNormal (replicate payload False) Nothing (replicate payload (VWord (fromIntegral offset)))) | offset <- [0 .. depth - 1]]
                plain (_, frame) = fKind frame /= FStop && fKind frame /= FUpdate
                pops = [CEnter (fid + offset) Nothing | offset <- reverse [0 .. depth - 1]] <> [CEnter below Nothing | (below, _) <- takeWhile plain (take extra chain)]
            pure (pushes <> pops)
        ),
        -- A collection in the middle of an epoch, so a gen2 cycle and its
        -- slices interleave with the operations.
        (max 1 (pCollectPercent profile `div` 20), Just (Gen.frequency [(2, pure [CCollect]), (1, pure [CCollectGeneration 1]), (2, pure [CCycle])])),
        ( pStackWeight profile,
          whenever (isJust topKind) $ do
            srt <- elementOr Nothing (Nothing : map Just (poolSrts pool))
            target <- genTarget profile pool (const True)
            catch <- Gen.bool
            pure (maybe [] (\value -> [CPush fid (if catch then FSCatch srt value else FSPrompt srt value)]) target)
        ),
        ( pStackWeight profile + pThunkWeight profile,
          whenever (isJust topKind && not (null plainThunks)) $ do
            thunk <- Gen.element plainThunks
            pure [CPush fid (FSUpdate thunk)]
        ),
        (pStackWeight profile, whenever (topKind == Just FUpdate) (fromMaybe (pure []) enterTop)),
        ( pStackWeight profile,
          whenever (isJust topKind && topKind /= Just FStop && entersPlain) $ case chain of
            (top, _) : _ -> pure [CEnter top Nothing]
            [] -> pure []
        ),
        (pStackWeight profile, whenever (isJust topKind && topKind /= Just FStop) (fromMaybe (pure []) enterTop)),
        (max 1 (pStackWeight profile `div` 2), whenever hasCatch (withTarget CRaise)),
        -- Thread operations.
        ( pThreadWeight profile,
          whenever (isJust topKind) $ do
            target <- genTarget profile pool (const True)
            pure (maybe [] (\action -> [CFork nextId fid action]) target)
        ),
        (pThreadWeight profile, whenever (isJust topKind && entersPlain) (pure [CYield])),
        (pThreadWeight profile, whenever (isJust topKind && entersPlain && runnable) (pure [CYield])),
        ( pThreadWeight profile,
          whenever (isJust topKind && runnable && not (null blackholed)) $ do
            thunk <- Gen.element blackholed
            pure [CBlock thunk]
        ),
        ( pThreadWeight profile,
          whenever (isJust topKind && not (null mvars)) $ do
            identity <- Gen.element mvars
            target <- genTarget profile pool (const True)
            let full = case object identity of
                  Just (MVar (MVarState (Just _) _ _ _)) -> True
                  _ -> False
            Gen.frequency
              [ (2, pure [CTake identity | full || runnable]),
                (1, pure [CRead identity | full || runnable]),
                ( 2,
                  pure
                    ( case target of
                        Just value | entersPlain && (not full || runnable) -> [CPut identity value]
                        _ -> []
                    )
                )
              ]
        ),
        -- A wake churn: a collection promotes the waiters of an MVar, a
        -- put wakes one, and the woken thread pops its frame and pushes
        -- new ones before the next collection. A dead waiter that still
        -- names the popped frame then meets the collector.
        ( pThreadWeight profile,
          whenever (isJust topKind && not (null blockedMVars)) $ do
            identity <- Gen.element blockedMVars
            target <- genTarget profile pool (const True)
            case target of
              Nothing -> pure []
              Just value ->
                let start = [CCollect, CPut identity value, CYield]
                    after = applyCommands start model
                    woken = case Map.lookup identity (mHeap model) of
                      Just (MVar (MVarState _ readers takers _)) -> map wThread (readers <> takers)
                      _ -> []
                    tail'
                      | mFailed after || mRunning after `notElem` woken = []
                      | otherwise = case runningTop after of
                          Just top
                            | Just entered <- enteredFrame top after,
                              maybe False (\f -> fKind f `elem` [FNormal, FCatch, FPrompt]) (Map.lookup entered (mFrames after)) ->
                                [CEnter top Nothing, CPush (mNextFid after) (FSNormal [] Nothing []), CPush (mNextFid after + 1) (FSNormal [] Nothing []), CCollect]
                          _ -> []
                 in pure (start <> tail')
        ),
        -- The running thread ends when another thread can run.
        ( max 1 (pThreadWeight profile `div` 2),
          whenever (topKind == Just FStop && runnable) $ case chain of
            (top, _) : _ -> pure [CEnter top Nothing]
            [] -> pure []
        )
      ]

-- * Driver

-- | One driver process per property. The process stays alive across cases
-- and restarts after a crash.
data Driver = Driver
  { driverExecutable :: FilePath,
    driverProcess :: MVar (Maybe Process)
  }

data Process = Process
  { processInput :: Handle,
    processOutput :: Handle,
    processError :: Handle,
    processHandle :: ProcessHandle
  }

-- | Compile the driver against a runtime with the verifier. Sanitizers are
-- used when the C compiler supports them and the sanitized driver runs
-- here, so the runtime archive is instrumented for this test rather than
-- taken from the store.
compileDriver :: IO (FilePath, FilePath)
compileDriver = do
  root <- lookupEnv "AIHC_TEST_ROOT" >>= maybe (getCurrentDirectory >>= findRoot) pure
  temporary <- getCanonicalTemporaryDirectory
  directory <- createTempDirectory temporary "aihc-gc-fuzz"
  let source = root </> "bin" </> "aihc" </> "compiler" </> "native" </> "test" </> "gc-fuzz" </> "aihc_gc_fuzz.c"
      executable = directory </> "aihc-gc-fuzz"
      -- The ticker changes the heap limit at random times, and the model of
      -- the driver gives each heap limit.
      base = ["-std=c11", "-O1", "-g", "-Wall", "-Wextra", "-Werror", "-DAIHC_GC_VERIFY", "-DAIHC_NO_TICKER"]
      -- The instrumented and the plain runtime differ in their C arguments,
      -- so each attempt gets its own cached archive.
      buildAndLink extra = do
        attempt <- tryIOError $ do
          build <- cachedRuntimeArchive Llvm (extra <> base)
          -- Link with the driver that built the archive, so the sanitizer
          -- runtime of the driver matches the instrumented runtime objects.
          (compiler, _targetArguments) <- backendCompiler Llvm
          let arguments =
                extra
                  <> base
                  <> concatMap (\include -> ["-I", include]) (runtimeBuildIncludeDirectories build)
                  <> [source, runtimeBuildArchive build, "-lm", "-lpthread", "-o", executable]
          readProcessWithExitCode compiler arguments ""
        pure $ case attempt of
          Left err -> Left (show err)
          Right (ExitSuccess, _, _) -> Right ()
          Right (ExitFailure _, _, message) -> Left message
      compilePlain =
        buildAndLink []
          >>= either (\message -> throwIO (userError ("cannot compile the collector fuzz driver:\n" <> message))) pure
  let compile = do
        sanitized <- buildAndLink ["-fsanitize=address,undefined", "-fno-sanitize-recover=all"]
        case sanitized of
          Left _ -> compilePlain
          Right () -> do
            usable <- driverAnswers executable
            unless usable compilePlain
  compile `onException` removeDirectoryRecursive directory
  pure (directory, executable)
  where
    findRoot directory = do
      exists <- doesFileExist (directory </> "bin" </> "aihc" </> "aihc.cabal")
      if exists
        then pure directory
        else do
          let parent = takeDirectory directory
          if parent == directory
            then throwIO (userError "Cannot find the GC driver. Set AIHC_TEST_ROOT to the repository root.")
            else findRoot parent

-- | Whether a freshly compiled driver starts and answers a trivial script.
--
-- Compiling with the sanitizers is not enough to know that they work here.
-- Inside the Nix sandbox on macOS the AddressSanitizer runtime never
-- finishes reserving its shadow memory: it stops in
-- @FindDynamicShadowStart@, so every sanitized binary hangs before @main@,
-- down to a hello world. Without this check the driver answers nothing and
-- each script waits out the time limit in 'runScript' instead. Ask the
-- driver a question it can answer immediately, and fall back to the plain
-- build when it cannot.
driverAnswers :: FilePath -> IO Bool
driverAnswers executable = do
  outcome <- timeout (10 * 1000000) (tryIOError (readProcessWithExitCode executable [] "end\n"))
  pure $ case outcome :: Maybe (Either IOException (ExitCode, String, String)) of
    Just (Right (ExitSuccess, output, _)) -> "done" `elem` lines output
    _ -> False

newDriver :: IO (FilePath, FilePath) -> IO Driver
newDriver getBuild = do
  (_, executable) <- getBuild
  Driver executable <$> newMVar Nothing

stopDriver :: Driver -> IO ()
stopDriver driver = modifyMVar (driverProcess driver) $ \state -> do
  mapM_ killProcess state
  pure (Nothing, ())

startProcess :: Driver -> IO Process
startProcess driver = do
  (Just input, Just output, Just errors, handle) <-
    createProcess (proc (driverExecutable driver) []) {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
  hSetBuffering input (BlockBuffering Nothing)
  pure (Process input output errors handle)

killProcess :: Process -> IO String
killProcess process = do
  terminateProcess (processHandle process)
  _ <- try (hClose (processInput process)) :: IO (Either IOException ())
  _ <- waitForProcess (processHandle process)
  errors <- try (hGetContents (processError process) >>= \text -> length text `seq` pure text) :: IO (Either IOException String)
  hClose (processOutput process)
  pure (fromRight "" errors)

-- | Run one script and return the driver's report lines.
runScript :: Driver -> String -> IO (Either String [String])
runScript driver script = modifyMVar (driverProcess driver) $ \state -> do
  process <- maybe (startProcess driver) pure state
  outcome <- try (exchange process) :: IO (Either SomeException (Maybe (Either String [String])))
  case outcome of
    Right (Just (Right output)) -> pure (Just process, Right output)
    Right (Just (Left message)) -> failed process message
    Right Nothing -> failed process "the driver did not answer within the time limit"
    Left exception -> do
      message <- killProcess process
      case fromException exception :: Maybe SomeAsyncException of
        Just _ -> throwIO exception
        Nothing -> pure (Nothing, Left ("the driver stopped: " <> show exception <> "\n" <> message))
  where
    -- The driver reports collections while it still reads the script, so
    -- a long script and its reports can fill both pipes at once. A thread
    -- of its own writes the script while this one reads the reports.
    exchange process = timeout (60 * 1000000) $ do
      written <- newEmptyMVar
      writer <- forkIO $ do
        outcome <- try (hPutStr (processInput process) script >> hPutStr (processInput process) "end\n" >> hFlush (processInput process)) :: IO (Either IOException ())
        putMVar written outcome
      ( do
          result <- collectLines (processOutput process) []
          _ <- takeMVar written
          pure result
        )
        `finally` killThread writer
    collectLines output acc = do
      line <- hGetLine output
      case words line of
        ["done"] -> pure (Right (reverse acc))
        ("fail" : message) -> pure (Left ("the driver rejected the script: " <> unwords message))
        _ -> collectLines output (line : acc)
    failed process message = do
      errors <- killProcess process
      let detail = if all isSpace errors then "" else "\ndriver stderr:\n" <> errors
      pure (Nothing, Left (message <> detail))
