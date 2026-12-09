module Conjure.Language.DomainSizeTest ( tests ) where

-- conjure
import Conjure.Prelude
import Conjure.Language.Constant
import Conjure.Language.Type
import Conjure.Language.Definition ( Model(mStatements), Statement(Declaration), Declaration(Letting), Expression(Constant) )
import qualified Conjure.Language.ParserCPrime as SolverSolution
import Conjure.Language.Domain
import Conjure.Language.DomainSizeOf ( domainSizeOf )

-- tasty
import Test.Tasty ( TestTree, testGroup )
import Test.Tasty.HUnit ( assertFailure, testCase, (@?=) )


domainSizeConstant :: (MonadFailDoc m ) => Domain () Constant -> m Integer
domainSizeConstant = domainSizeOf

tests :: TestTree
tests = testGroup "domainSize"
    [ testCase "domain size of bool is 2" $
        domainSizeConstant DomainBool @?= Right 2
    , testCase "an empty matrix in a solver solution has an empty index domain" $
        case SolverSolution.parseModel "letting m be ([] : `matrix indexed by [int()] of int`)" of
            Right model | [Declaration (Letting _ (Constant value))] <- mStatements model ->
                viewConstantMatrix value @?= Just (mkDomainIntB 1 0, [])
            result -> assertFailure (show result)
    , testCase "domain size of int(1..100)" $
        domainSizeConstant (DomainInt TagInt [RangeBounded ((ConstantInt TagInt) 1) ((ConstantInt TagInt) 100)]) @?= Right 100
    , testCase "domain size of int(1,...,100)" $
        domainSizeConstant (DomainInt TagInt (map (RangeSingle . (ConstantInt TagInt)) [1 .. 100])) @?= Right 100
    , testCase "domain size of int(13)" $
        domainSizeConstant (DomainInt TagInt [RangeSingle ((ConstantInt TagInt) 13)]) @?= Right 1
    , testCase "domain size of int(13,1..100)" $
        domainSizeConstant (DomainInt TagInt [ RangeSingle ((ConstantInt TagInt) 13)
                                      , RangeBounded ((ConstantInt TagInt) 1) ((ConstantInt TagInt) 100)
                                      ]) @?= Right 100
    , testCase "domain size of int(113,1..100)" $
        domainSizeConstant (DomainInt TagInt [ RangeSingle ((ConstantInt TagInt) 113)
                                      , RangeBounded ((ConstantInt TagInt) 1) ((ConstantInt TagInt) 100)
                                      ]) @?= Right 101
    , testCase "domain size of set of bool #1" $
        domainSizeConstant (DomainSet () (SetAttr SizeAttr_None) DomainBool) @?= Right 4
    , testCase "domain size of set of bool #2" $
        let setOfSize n = DomainSet () (SetAttr (SizeAttr_Size n))
        in  domainSizeConstant (setOfSize ((ConstantInt TagInt) 2) DomainBool) @?= Right 1
    ]

