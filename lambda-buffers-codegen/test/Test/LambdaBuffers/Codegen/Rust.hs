module Test.LambdaBuffers.Codegen.Rust (tests) where

import Control.Lens ((^.))
import Data.Aeson qualified as A
import Data.Default (Default (def))
import Data.Foldable (Foldable (toList))
import Data.Functor (void)
import Data.Map qualified as Map
import Data.Map.Ordered qualified as OMap
import Data.Text (Text)
import LambdaBuffers.Codegen.Rust.Config qualified as R
import LambdaBuffers.Codegen.Rust.Print.TyDef (collectPhantomTyArgs, recFieldTys, sumCtorTys)
import LambdaBuffers.ProtoCompat qualified as PC
import LambdaBuffers.ProtoCompat.Indexing (indexTyDefs)
import Paths_lambda_buffers_codegen qualified as Paths
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "LambdaBuffers.Codegen.Rust"
    [ configParses
    , phantomTyArgs
    ]

configParses :: TestTree
configParses = testCase "Rust config parses" $ do
  preludeBaseConfigFp <- Paths.getDataFileName "data/rust-prelude-base.json"
  void $ readRustConfig preludeBaseConfigFp
  plutusPlaConfigFp <- Paths.getDataFileName "data/rust-plutus-pla.json"
  void $ readRustConfig plutusPlaConfigFp

readRustConfig :: FilePath -> IO R.Config
readRustConfig f = do
  mayCfg <- A.decodeFileStrict f
  case mayCfg of
    Nothing -> error $ "Invalid Rust configuration file " <> f
    Just cfg -> return cfg

phantomTyArgs :: TestTree
phantomTyArgs =
  testGroup
    "Phantom type arguments"
    [ testCase "type argument used directly" $
        phantoms "Direct" @?= Right []
    , testCase "type argument that's never used" $
        phantoms "Phantom" @?= Right ["a"]
    , testCase "type argument applied to an opaque type" $
        phantoms "InOpaque" @?= Right []
    , testCase "type argument applied to nested opaque types" $
        phantoms "InNestedOpaque" @?= Right []
    , testCase "type argument applied to a transparent type inside of an opaque type" $
        phantoms "CreateScriptsRequest" @?= Right []
    , testCase "type argument applied to a phantom type argument" $
        phantoms "InPhantom" @?= Right ["a"]
    , testCase "type argument applied to a type that names its type arguments differently" $
        phantoms "Renamed" @?= Right ["b"]
    , testCase "type argument applied to a foreign type that refers to its own module" $
        phantoms "InForeign" @?= Right []
    , testCase "type argument used in a recursive type" $
        phantoms "Rec" @?= Right []
    , testCase "type argument that's never used in a recursive type" $
        phantoms "RecPhantom" @?= Right ["a"]
    ]

{- | Names of the type arguments of a `Foo` type definition that the Rust backend
 has to make a PhantomData for.
-}
phantoms :: Text -> Either String [Text]
phantoms tyN =
  case Map.lookup (PC.mkInfoLess fooMn, PC.mkInfoLess $ tn tyN) iTyDefs of
    Nothing -> Left $ "Type definition not found " <> show tyN
    Just (PC.TyDef tyN' (PC.TyAbs tyArgs tyBody _) _) ->
      Right
        [ varName
        | PC.TyArg (PC.VarName varName _) _ _ <- collectPhantomTyArgs iTyDefs fooMn tyN' (tyBodyTys tyBody) (toList tyArgs)
        ]
  where
    iTyDefs :: PC.TyDefs
    iTyDefs = indexTyDefs compilerInput

    tyBodyTys :: PC.TyBody -> [PC.Ty]
    tyBodyTys (PC.OpaqueI _) = []
    tyBodyTys (PC.SumI (PC.Sum ctors _)) = sumCtorTys ctors
    tyBodyTys (PC.ProductI (PC.Product fields _)) = fields
    tyBodyTys (PC.RecordI (PC.Record fields _)) = recFieldTys fields

{- | The schemas under test.

 ```
 module Prelude

 opaque Text
 opaque Maybe a
 opaque List a
 opaque Map k v
 ```

 ```
 module Bar

 prod Inner a = a
 prod Wrapper a = (Inner a)
 ```

 ```
 module Foo

 import Prelude
 import Bar (Wrapper)

 prod Direct a = a
 prod Phantom a = Text
 prod InOpaque a = (Maybe a)
 prod InNestedOpaque a = (List (Maybe a))
 record ScriptDatum a = { scriptType : a, redeemer : Text }
 record CreateScriptsRequest a = { scripts : Map Text (ScriptDatum a) }
 prod InPhantom a b = (Phantom a) b
 record Named b = { items : List b }
 prod Renamed a b = (Named a)
 prod Inner a = Text
 prod InForeign a = (Wrapper a)
 sum Rec a = Nil | Cons a (Rec a)
 sum RecPhantom a = Stop | Go (RecPhantom a)
 ```
-}
compilerInput :: PC.CodegenInput
compilerInput =
  ci
    [ md
        preludeMn
        [ td "Text" [] opq
        , td "Maybe" ["a"] opq
        , td "List" ["a"] opq
        , td "Map" ["k", "v"] opq
        ]
    , md
        barMn
        [ td "Inner" ["a"] $ prod [tv "a"]
        , td "Wrapper" ["a"] $ prod [lr "Inner" @ [tv "a"]]
        ]
    , md
        fooMn
        [ td "Direct" ["a"] $ prod [tv "a"]
        , td "Phantom" ["a"] $ prod [prelude "Text"]
        , td "InOpaque" ["a"] $ prod [prelude "Maybe" @ [tv "a"]]
        , td "InNestedOpaque" ["a"] $ prod [prelude "List" @ [prelude "Maybe" @ [tv "a"]]]
        , td "ScriptDatum" ["a"] $ recrd [("scriptType", tv "a"), ("redeemer", prelude "Text")]
        , td "CreateScriptsRequest" ["a"] $ recrd [("scripts", prelude "Map" @ [prelude "Text", lr "ScriptDatum" @ [tv "a"]])]
        , td "InPhantom" ["a", "b"] $ prod [lr "Phantom" @ [tv "a"], tv "b"]
        , td "Named" ["b"] $ recrd [("items", prelude "List" @ [tv "b"])]
        , td "Renamed" ["a", "b"] $ prod [lr "Named" @ [tv "a"]]
        , td "Inner" ["a"] $ prod [prelude "Text"]
        , td "InForeign" ["a"] $ prod [fr barMn "Wrapper" @ [tv "a"]]
        , td "Rec" ["a"] $ sum' [("Nil", []), ("Cons", [tv "a", lr "Rec" @ [tv "a"]])]
        , td "RecPhantom" ["a"] $ sum' [("Stop", []), ("Go", [lr "RecPhantom" @ [tv "a"]])]
        ]
    ]
  where
    prelude :: Text -> PC.Ty
    prelude = fr preludeMn

preludeMn :: PC.ModuleName
preludeMn = mn ["Prelude"]

barMn :: PC.ModuleName
barMn = mn ["Bar"]

fooMn :: PC.ModuleName
fooMn = mn ["Foo"]

ci :: [PC.Module] -> PC.CodegenInput
ci mods = PC.CodegenInput $ Map.fromList [(PC.mkInfoLess $ m ^. #moduleName, m) | m <- mods]

md :: PC.ModuleName -> [PC.TyDef] -> PC.Module
md mn' tds = PC.Module mn' (Map.fromList [(PC.mkInfoLess $ td' ^. #tyName, td') | td' <- tds]) mempty mempty mempty mempty def

mn :: [Text] -> PC.ModuleName
mn parts = PC.ModuleName [PC.ModuleNamePart p def | p <- parts] def

tn :: Text -> PC.TyName
tn n = PC.TyName n def

vn :: Text -> PC.VarName
vn n = PC.VarName n def

td :: Text -> [Text] -> PC.TyBody -> PC.TyDef
td tyN args body = PC.TyDef (tn tyN) (PC.TyAbs (OMap.fromList $ arg <$> args) body def) def
  where
    arg :: Text -> (PC.InfoLess PC.VarName, PC.TyArg)
    arg an = (PC.mkInfoLess $ vn an, PC.TyArg (vn an) (PC.Kind $ PC.KindRef PC.KType) def)

opq :: PC.TyBody
opq = PC.OpaqueI def

prod :: [PC.Ty] -> PC.TyBody
prod tys = PC.ProductI $ PC.Product tys def

recrd :: [(Text, PC.Ty)] -> PC.TyBody
recrd fields = PC.RecordI $ PC.Record (OMap.fromList [(PC.mkInfoLess $ fn n, PC.Field (fn n) ty) | (n, ty) <- fields]) def
  where
    fn :: Text -> PC.FieldName
    fn n = PC.FieldName n def

sum' :: [(Text, [PC.Ty])] -> PC.TyBody
sum' ctors = PC.SumI $ PC.Sum (OMap.fromList [(PC.mkInfoLess $ cn n, PC.Constructor (cn n) (PC.Product tys def)) | (n, tys) <- ctors]) def
  where
    cn :: Text -> PC.ConstrName
    cn n = PC.ConstrName n def

tv :: Text -> PC.Ty
tv n = PC.TyVarI $ PC.TyVar $ vn n

lr :: Text -> PC.Ty
lr n = PC.TyRefI $ PC.LocalI $ PC.LocalRef (tn n) def

fr :: PC.ModuleName -> Text -> PC.Ty
fr mn' n = PC.TyRefI $ PC.ForeignI $ PC.ForeignRef (tn n) mn' def

(@) :: PC.Ty -> [PC.Ty] -> PC.Ty
(@) f as = PC.TyAppI $ PC.TyApp f as def
