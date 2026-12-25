{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Abstract (Handler, Shade, Titled, choice, dark, lifted, pairSum)
import Data.Bits (finiteBitSize)
import Data.String (IsString (..))
import GHC.Event (evtRead, evtWrite)
import Language.Haskell.TH (Con (..), Dec (..), Info (..), Type (..), conE, conP, lamCaseE, listE, match, nameBase, newName, normalB, reify, varE, varP)
import Language.Haskell.TH.Syntax (lift, mkNameG_tc, mkNameG_v, runIO)

newtype Label = Label String
  deriving (Show)

instance IsString Label where
  fromString = Label

main :: IO ()
main = do
  -- A native splice has the word size of the host. A splice in the
  -- WebAssembly engine has 32 bits.
  print $(lift (finiteBitSize (0 :: Int)))
  -- A native splice can write to its standard output. The output must not
  -- go into the protocol of the engine.
  print $(runIO (putStrLn "output of a splice") >> lift (3 :: Int))
  -- The lift of a String is a string literal, as in GHC. Thus,
  -- OverloadedStrings gives it a type that is not String.
  print ($(lift ("text" :: String)) :: Label)
  -- A typed splice lifts values of types that "Abstract" exports without
  -- their constructors.
  print (pairSum $$lifted)
  print $$choice
  -- A splice can name the constructors of a type that "Abstract" exports
  -- without its constructors. The splice gets the names from reify.
  print
    $( do
         info <- reify ''Shade
         names <- case info of
           TyConI (DataD _ _ _ _ constructors _) -> pure [name | NormalC name _ <- constructors]
           _ -> fail "Shade is not a data type"
         value <- newName "value"
         let field = lamCaseE [match (conP name [varP value]) (normalB (varE value)) [] | name <- names]
             built = listE [[|$(conE name) 1|] | name <- names]
         [|map $field (dark : $built)|]
     )
  -- A splice can name an entity of GHC's package ghc-internal with
  -- mkNameG, as text-show does. The names refer to the aihc package that
  -- has the module.
  print
    $( do
         info <- reify (mkNameG_tc "ghc-internal" "GHC.Internal.Event.Manager" "FdKey")
         case info of
           TyConI (DataD _ _ _ _ [RecC _ fields] _) -> lift (length fields)
           _ -> fail "FdKey is not a record"
     )
  print ($(varE (mkNameG_v "ghc-internal" "GHC.Internal.Event.Internal.Types" "eventIs")) evtRead evtRead, $(varE (mkNameG_v "ghc-internal" "GHC.Internal.Event.Internal.Types" "eventIs")) evtRead evtWrite)
  -- The reify of a class gives the type synonym that an instance head
  -- writes, as in GHC. The splices of relational-query-HDBC compare it.
  print
    $( do
         info <- reify ''Titled
         case info of
           ClassI _ [InstanceD _ _ (AppT _ (ConT argument)) _] -> lift (nameBase argument)
           _ -> fail "Titled does not have one instance for a type constructor"
     )
  -- The reify of a data type gives the parameters that only its kind
  -- signature gives, as in GHC. The splices of data-effects read the last
  -- parameters.
  print
    $( do
         info <- reify ''Handler
         case info of
           TyConI (DataD _ _ parameters _ _ _) -> lift (length parameters)
           _ -> fail "Handler is not a data type"
     )
