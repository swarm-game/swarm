{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- |
-- SPDX-License-Identifier: BSD-3-Clause
--
-- Swarm unit tests
module TestPretty where

import Control.Lens ((^.))
import Data.Fix (Fix (..))
import Swarm.Language.Parser.QQ (astQ)
import Swarm.Language.Syntax hiding (mkOp)
import Swarm.Language.Types
import Swarm.Pretty
import Test.Tasty
import Test.Tasty.HUnit
import Witch (into)

testPrettyConst :: TestTree
testPrettyConst =
  testGroup
    "Language - pretty"
    [ testCase
        "operators #8 - function application unchanged"
        (equalPrettyLine @(Term Raw) "f say" $ [astQ| f say |] ^. sTerm)
    , testCase
        "operators #8 - double function application unchanged"
        (equalPrettyLine @(Term Raw) "f () ()" $ [astQ| f () () |] ^. sTerm)
    , testCase
        "operators #8 - embrace operator parameter"
        ( equalPrettyLine @(Term Raw) "f (==)" $
            TApp (TVar "f") (TConst Eq)
        )
    , testCase
        "operators #8 - unary negation"
        ( equalPrettyLine @(Term Raw) "-3" $
            TApp (TConst Neg) (TInt 3 Decimal)
        )
    , testCase
        "operators #8 - double unary negation"
        ( equalPrettyLine @(Term Raw) "-(-1)" $
            TApp (TConst Neg) $
              TApp (TConst Neg) (TInt 1 Decimal)
        )
    , testCase
        "operators #8 - unary negation with strongly fixing binary operator"
        ( equalPrettyLine "-1 ^ (-2)"
            . TApp (TConst Neg)
            . mkOp' Exp (TInt 1 Decimal)
            $ TApp (TConst Neg) (TInt 2 Decimal)
        )
    , testCase
        "operators #8 - unary negation with weakly fixing binary operator"
        ( equalPrettyLine "-(1 + -2)"
            . TApp (TConst Neg)
            . mkOp' Add (TInt 1 Decimal)
            $ TApp (TConst Neg) (TInt 2 Decimal)
        )
    , testCase
        "operators #8 - simple infix operator"
        (equalPrettyLine @(Term Raw) "1 == 2" $ [astQ| 1 == 2 |] ^. sTerm)
    , testCase
        "operators #8 - infix operator with less fixing inner operator"
        (equalPrettyLine @(Term Raw) "1 * (2 + 3)" $ [astQ| 1 * (2 + 3) |] ^. sTerm)
    , testCase
        "operators #8 - infix operator with more fixing inner operator"
        ( equalPrettyLine "1 + 2 * 3" $
            mkOp' Add (TInt 1 Decimal) (mkOp' Mul (TInt 2 Decimal) (TInt 3 Decimal))
        )
    , testCase
        "operators #8 - infix operator right associativity"
        ( equalPrettyLine "2 ^ 4 ^ 8" $
            mkOp' Exp (TInt 2 Decimal) (mkOp' Exp (TInt 4 Decimal) (TInt 8 Decimal))
        )
    , testCase
        "operators #8 - infix operator right associativity not applied to left"
        (equalPrettyLine @(Term Raw) "(2 ^ 4) ^ 8" $ [astQ| (2 ^ 4) ^ 8 |] ^. sTerm)
    , testCase
        "pairs #225 - nested pairs are printed right-associative"
        (equalPrettyLine @(Term Raw) "(1, 2, 3)" $ [astQ| (1, (2, 3)) |] ^. sTerm)
    , testCase
        "type ascription"
        (equalPrettyLine @(Term Raw) "1 : Int" $ [astQ| 1 : Int |] ^. sTerm)
    , testCase
        "lambda precedence (#1468)"
        ( equalPrettyLine "\\m. case m (\\x. x + 1) (\\y. y * 2)" $
            TLam
              "m"
              Nothing
              ( TConst Case
                  :$: RTerm (TVar "m")
                  :$: RTerm (TLam "x" Nothing (mkOp' Add (TVar "x") (TInt 1 Decimal)))
                  :$: RTerm (TLam "y" Nothing (mkOp' Mul (TVar "y") (TInt 2 Decimal)))
              )
        )
    , testGroup
        "types"
        [ testCase
            "Void type"
            (equalPrettyLine "Void" TyVoid)
        , testCase
            "Unit type"
            (equalPrettyLine "Unit" TyUnit)
        , testCase
            "Function type"
            (equalPrettyLine "Int -> Cmd Unit" $ TyInt :->: TyCmd TyUnit)
        , testCase
            "Cmd type"
            (equalPrettyLine "Cmd (Int -> Int)" $ TyCmd (TyInt :->: TyInt))
        , testCase
            "Product type"
            (equalPrettyLine "Int * Int" $ TyInt :*: TyInt)
        , testCase
            "Sum type"
            (equalPrettyLine "Int + Int" $ TyInt :+: TyInt)
        , testCase
            "Sum of sum right"
            (equalPrettyLine "Int + (Unit + Bool)" $ TyInt :+: (TyUnit :+: TyBool))
        , testCase
            "Sum of sum left"
            (equalPrettyLine "(Int + Unit) + Bool" $ (TyInt :+: TyUnit) :+: TyBool)
        , testCase
            "Product of product right"
            (equalPrettyLine "Int * (Unit * Bool)" $ TyInt :*: (TyUnit :*: TyBool))
        , testCase
            "Product of product left"
            (equalPrettyLine "(Int * Unit) * Bool" $ (TyInt :*: TyUnit) :*: TyBool)
        , testCase
            "Product of sum"
            (equalPrettyLine "Int * (Unit + Bool)" $ TyInt :*: (TyUnit :+: TyBool))
        , testCase
            "Sum of product"
            (equalPrettyLine "Int + (Unit * Bool)" $ TyInt :+: (TyUnit :*: TyBool))
        , testCase
            "Product of function"
            (equalPrettyLine "Int * (Unit -> Bool)" $ TyInt :*: (TyUnit :->: TyBool))
        , testCase
            "Function of product"
            (equalPrettyLine "Int -> (Unit * Bool)" $ TyInt :->: (TyUnit :*: TyBool))
        , testCase
            "Function of function right"
            (equalPrettyLine "Int -> Unit -> Bool" $ TyInt :->: (TyUnit :->: TyBool))
        , testCase
            "Function of function left"
            (equalPrettyLine "(Int -> Unit) -> Bool" $ (TyInt :->: TyUnit) :->: TyBool)
        , testCase
            "density (two nested products)"
            ( equalPrettyLine "((Int * Int) * (Int * Int)) -> Cmd Int" $
                ((TyInt :*: TyInt) :*: (TyInt :*: TyInt)) :->: TyCmd TyInt
            )
        ]
    , testGroup
        "types but with limited width for pretty printing"
        [ testCase
            "Void type"
            (equalPrettyWidth 10 "Void" TyVoid)
        , testCase
            "Function type"
            (equalPrettyWidth 20 "Int -> Cmd Unit" $ TyInt :->: TyCmd TyUnit)
        , testCase
            "Cmd type"
            (equalPrettyWidth 20 "Cmd (Int -> Int)" $ TyCmd (TyInt :->: TyInt))
        , testCase
            "Product type"
            (equalPrettyWidth 20 "Int * Int" $ TyInt :*: TyInt)
        , testCase
            "Function of function right"
            (equalPrettyWidth 10 "Int ->\nUnit ->\nBool" $ TyInt :->: (TyUnit :->: TyBool))
        , testCase
            "Function of function left"
            (equalPrettyWidth 20 "(Int -> Unit) ->\nBool" $ (TyInt :->: TyUnit) :->: TyBool)
        , testCase
            "density (two nested products) with  nested indentation"
            ( equalPrettyWidth 20 "(\n  (Int * Int) * (\n    Int * Int\n  )\n) -> Cmd Int" $
                ((TyInt :*: TyInt) :*: (TyInt :*: TyInt)) :->: TyCmd TyInt
            )
        , testCase
            "Resonate"
            ( equalPrettyWidth 40 "Text -> ((Int * Int) * (Int * Int)) ->\nCmd (Unit + (Int * Int))" $
                TyText :->: ((TyInt :*: TyInt) :*: (TyInt :*: TyInt)) :->: TyCmd (TyUnit :+: (TyInt :*: TyInt))
            )
        ]
    , testGroup
        "tydef"
        [ testCase "tydef alias" $
            equalPrettyLine @(Term Raw) "tydef X = Int end" $
              TTydef "X" (mkTrivPoly TyInt) Nothing (TConst Noop)
        , testCase "tydef alias + pure" $
            equalPrettyLine @(Term Raw) "tydef X = Int end\n\npure ()" $
              TTydef "X" (mkTrivPoly TyInt) Nothing (TApp (TConst Pure) TUnit)
        , testCase "tydef Maybe" $
            equalPrettyLine @(Term Raw) "tydef Maybe a = Unit + a end" $
              TTydef "Maybe" (mkQPoly (TyUnit :+: TyVar "a")) Nothing (TConst Noop)
        , testCase "tydef multi-arg" $
            equalPrettyLine @(Term Raw) "tydef Foo a b c d = Unit + ((a * b) + ((c -> d) * a)) end" $
              TTydef
                "Foo"
                ( mkQPoly
                    (TyUnit :+: (TyVar "a" :*: TyVar "b") :+: ((TyVar "c" :->: TyVar "d") :*: TyVar "a"))
                )
                Nothing
                (TConst Noop)
        , testCase "consecutive tydef" $
            equalPrettyLine @(Term Raw) "tydef X = Int end\n\ntydef Y = Bool end" $
              TTydef "X" (mkTrivPoly TyInt) Nothing (TTydef "Y" (mkTrivPoly TyBool) Nothing (TConst Noop))
        ]
    , testGroup
        "recursive types"
        [ testCase "nat" $
            equalPrettyLine "rec n. Unit + n" $
              TyRec "n" (TyUnit :+: Fix (TyRecVarF NZ))
        , testCase "list" $
            equalPrettyLine "rec list. Unit + (a * list)" $
              TyRec "list" (TyUnit :+: (TyVar "a" :*: Fix (TyRecVarF NZ)))
        , testCase "rose" $
            equalPrettyLine "rec r. a * (rec l. Unit + (r * l))" $
              TyRec "r" (TyVar "a" :*: TyRec "l" (TyUnit :+: (Fix (TyRecVarF (NS NZ)) :*: Fix (TyRecVarF NZ))))
        ]
    ]
 where
  equalPrettyLine :: PrettyPrec a => String -> a -> Assertion
  equalPrettyLine expected = assertEqual "" expected . into @String . prettyTextLine

  equalPrettyWidth :: PrettyPrec a => Int -> String -> a -> Assertion
  equalPrettyWidth width expected doc = assertEqual "" expected . into @String $ prettyTextWidth doc width
