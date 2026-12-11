{-# LANGUAGE OverloadedStrings #-}

module Test.Tc.Interface (tcInterfaceTests) where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc
import Aihc.Tc.Env (addInstanceEnv, instanceInfoKey, instanceEnvForClass, instanceEnvForClassArguments, instanceEnvFromIndex, instanceEnvFromList, instanceEnvList, instanceEnvSince)
import Aihc.Tc.Types (mkTyConWithOrigin)
import Control.Exception (ErrorCall, evaluate, try)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tc.Wiring (primTcWiring)

tcInterfaceTests :: TestTree
tcInterfaceTests =
  testGroup
    "type interface"
    [ -- Source text cannot create two interface values for one global type identity.
      -- This test verifies rejection of inconsistent internal artifacts.
      testCase "rejects conflicting type constructor interface values" $ do
        let merged = mergeTcInterface CheckMergedFacts canonicalInterface supportInterface
        result <- try (evaluate (length (tcInterfaceTyCons merged))) :: IO (Either ErrorCall Int)
        case result of
          Left _ -> pure ()
          Right _ -> assertFailure "expected a conflicting interface value exception",
      -- A compile that is not linting trusts the interfaces it merges, so
      -- the same conflict goes unreported and the left side stands.
      testCase "takes the left value without checking for conflicts" $ do
        let merged = mergeTcInterface TrustMergedFacts canonicalInterface supportInterface
        result <- try (evaluate (map tciName (tcInterfaceTyCons merged))) :: IO (Either ErrorCall [Text])
        case result of
          Left _ -> assertFailure "expected an unchecked merge to succeed"
          Right names -> names @?= ["List"],
      -- An environment from the union of two indexes must give each
      -- instance in the order that an environment from one list gives.
      testCase "gives the instances of an index union in list order" $ do
        let leftIndex = instanceIndexFromMap leftInstances
            rightIndex = instanceIndexFromMap rightInstances
            listEnv = instanceEnvFromList (Map.elems (Map.union leftInstances rightInstances))
            indexEnv = instanceEnvFromIndex (instanceIndexUnion leftIndex rightIndex)
            withLocal env = foldr addInstanceEnv env localInstances
            arguments = [[], [headType "A"], [headType "B"], [headType "C"], [openType]]
            views env =
              ( map instanceInfoKey (instanceEnvList env),
                [map instanceInfoKey (instanceEnvForClass classTyCon env) | classTyCon <- classTyCons],
                [ map instanceInfoKey (instanceEnvForClassArguments classTyCon argument env)
                | classTyCon <- classTyCons,
                  argument <- arguments
                ]
              )
        views indexEnv @?= views listEnv
        views (withLocal indexEnv) @?= views (withLocal listEnv)
        map instanceInfoKey (instanceEnvSince (withLocal indexEnv) indexEnv) @?= map instanceInfoKey localInstances
    ]
  where
    kinds = mkTcKinds (primTcWiring (PackageId "aihc-prim"))
    listTyCon = mkTyConWithOrigin (PackageId "aihc-prim") "GHC.Types" "[]" 1
    listKind = Scheme [] [] [] (TcFunTy (typeKind kinds) (typeKind kinds))
    canonicalInfo = TyConInfo "List" 1 listTyCon listKind DataTyCon Nothing Nothing
    supportInfo = TyConInfo "[]" 1 listTyCon listKind DataTyCon Nothing Nothing
    canonicalInterface = emptyTcInterface {tcInterfaceTyConMap = Map.singleton (tyConKey listTyCon) canonicalInfo}
    supportInterface = emptyTcInterface {tcInterfaceTyConMap = Map.singleton (tyConKey listTyCon) supportInfo}
    classTyCons = [mkTyConWithOrigin (PackageId "p") "M" name 1 | name <- ["Show", "Eq", "Other"]]
    headType name = TcTyConApp (mkTyConWithOrigin (PackageId "p") "M" name 0) [] []
    openType = TcFunTy (headType "A") (headType "B")
    instanceOf :: Int -> Text -> Text -> TcType -> InstanceInfo
    instanceOf classIndex package name instanceHead =
      InstanceInfo
        { iiClass = classTyCons !! classIndex,
          iiDictName = name,
          iiDictOrigin = (package, "M"),
          iiDictType = instanceHead,
          iiTyVars = [],
          iiContext = [],
          iiHead = [instanceHead],
          iiIncoherent = False
        }
    instanceMap instances = Map.fromList [(instanceInfoKey info, info) | info <- instances]
    leftInstances =
      instanceMap
        [ instanceOf 0 "q" "showA" (headType "A"),
          instanceOf 0 "a" "showB" (headType "B"),
          instanceOf 0 "m" "showOpen" openType,
          instanceOf 1 "z" "eqA" (headType "A"),
          instanceOf 1 "b" "eqOpen" openType
        ]
    rightInstances =
      instanceMap
        [ instanceOf 0 "q" "showA" (headType "A"),
          instanceOf 0 "c" "showA2" (headType "A"),
          instanceOf 0 "x" "showOpen2" openType,
          instanceOf 1 "k" "eqB" (headType "B"),
          instanceOf 1 "d" "eqA2" (headType "A")
        ]
    localInstances =
      [ instanceOf 0 "local" "showLocalA" (headType "A"),
        instanceOf 0 "local" "showLocalOpen" openType,
        instanceOf 1 "local" "eqLocalB" (headType "B")
      ]
