{-# LANGUAGE OverloadedStrings #-}
module Problems.SimpleProblems(
  yes,
  notYes
)
where
import qualified DTS.DTTdeBruijn as U
import ProblemBase as PB

yes :: [TestType]
yes = [
  membershipTest1,
  membershipTest2,
  membershipTestForward1,
  membershipTestForward2,
  eqIntroTest1,
  piIntroTest1,
  piIntroTest2,
  piIntroTest3,
  piElimTest1,
  piElimTest2,
  piElimTest3,
  piElimTest4,
  eqElimTest1,
  eqElimTest2,
  eqElimTest3,
  eqElimTest4,
  eqElimTest5,
  transTest1,
  transTest2,
  transTest3,
  transTest4,
  transTest5,
  transTest6,
  transTest7,
  transTest8,
  eqElimTestApp,
  eqElimTestApp2,
  eqElimTestSigma1,
  eqElimTestPi1,
  eqElimTestPi2,
  eqElimTestPi3,
  eqElimTestSigma2,
  dneTest1,
  dneTest2,
  dneTest3,
  dneTest4,
  sigmaIntroTest1,
  sigmaIntroTest2,
  sigmaElimTest,
  sigmaElimTest2,
  sigmaElimTest3,
  piElimTest5,
  piElimTest6,
  dneTest5,
  disjointIntroTest1,
  disjointIntroTest2,
  disjointElimTest,
  disjointTest1,
  disjointTest2,
  disjointTest3,
  disjointTest4,
  disjointTest5,
  disjointTest6,
  disjointTest7,
  disjointTest8,
  disjointTest9,
  disjointTest10,
  disjointVarResultTest,
  disjointVarDisjTest,
  disjointVarResultClassicalTest,
  disjointArrowTest,
  nestedDisjunction,
  disjointElimDependentHypTest,
  disjointElimSameTypeTwoTest,
  disjointElimSameTypeDependentTest,
  sigmaProjArgTest,
  sigmaProjTermTest,
  sigmaCaseTailTermTest
  ]

notYes :: [TestType]
notYes = [
  membershipTestNotFound,
  membershipTestNotFound2,
  membershipTestNotFound3,
  piElimTestNotFound1,
  piElimTestNotFound2,
  eqIntroTestNotFound,
  eqElimTestSigmaNotFound,
  eqElimTestPiNotFound,
  eqElimTestNotFound1,
  disjointArrowNotFoundTest,
  disjointElimSameTypeTwoMissingTest,
  false]


membershipTest1 :: TestType
membershipTest1 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Con "entity"]
    pre_type = U.Con "entity"
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

membershipTest2 :: TestType
membershipTest2 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Con "entity"]
    pre_type = U.Con "entity"
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

membershipTestNotFound :: TestType
membershipTestNotFound =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Type]
    pre_type = U.Con "entity"
  in (False,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

membershipTestNotFound2 :: TestType
membershipTestNotFound2 =
  let
    sigEnv = [("q",U.Type),("p",U.Type),("entity",U.Type)]
    varEnv = [U.Con "p"]
    pre_type = U.App (U.Con "q") (U.Con "p")
  in (False,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

membershipTestNotFound3 :: TestType
membershipTestNotFound3 =
  let
    sigEnv = [("q",U.Type),("p",U.Type),("entity",U.Type)]
    varEnv = [U.Var 0,U.Type,U.Type]
    pre_type = U.Var 2
  in (False,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

membershipTestForward1 :: TestType
membershipTestForward1 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Sigma (U.Type) $U.Sigma U.Type (U.Con "entity")]
    pre_type = U.Con "entity"
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

membershipTestForward2 :: TestType
membershipTestForward2 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Pi (U.Con "entity") $U.Sigma (U.Con "entity") (U.Type)]
    pre_type = U.Pi (U.Con "entity") U.Type
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

eqIntroTest1 :: TestType
eqIntroTest1 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Con "entity",U.Pi (U.Con "entity") $U.Sigma (U.Con "entity") (U.Con "entity")]
    pre_type = U.Eq (U.Con "entity") (U.Var 0) (U.Var 0)
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piIntroTest1 :: TestType
piIntroTest1 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Con "entity"]
    pre_type = U.Pi (U.Var 0) (U.Var 1)
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piIntroTest2 :: TestType
piIntroTest2 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Con "entity",U.Type,U.Con "entity"]
    pre_type = U.Pi (U.Var 1) (U.Con "entity")
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piIntroTest3 :: TestType
piIntroTest3 =
  let
    sigEnv = [("event",U.Pi (U.Con "entity") U.Type),("entity",U.Type)]
    varEnv = [U.Con "entity",U.Type,U.Pi (U.Con "entity") U.Type]
    pre_type = U.Pi (U.Var 1) (U.Con "entity")
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTest1 :: TestType
piElimTest1 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Pi (U.Var 2) (U.Var 1) ,U.Type,U.Var 0,U.Type]
    pre_type = U.Var 2
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTest2 :: TestType
piElimTest2 =
  let
    sigEnv = [("r",U.Type),("q",U.Type),("p",U.Type),("entity",U.Type)]
    varEnv = [U.Type,U.Pi (U.Con "p") (U.Pi (U.Con "q") (U.Con "r")),U.Con "q",U.Con "p"]
    pre_type = U.Con "r"
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTest3 :: TestType
piElimTest3 =
  let
    sigEnv = [("r",U.Type),("q",U.Type),("p",U.Type),("entity",U.Type)]
    varEnv = [U.Type,U.Pi (U.Con "p") (U.Pi (U.Con "p")(U.Pi (U.Con "q") (U.Con "r"))),U.Con "p"]
    pre_type = U.Pi (U.Con "q") (U.Con "r")
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTest4 :: TestType
piElimTest4 =
  let
    sigEnv = [("man",U.Pi (U.Con "entity") U.Type),("girl",U.Pi (U.Con "entity") U.Type),("x",U.Con "entity"),("event",U.Pi (U.Con "entity") U.Type),("entity",U.Type)]
    varEnv = [U.Pi (U.Con "entity") (U.Pi (U.App (U.Con "girl") (U.Var 0)) (U.App (U.Con "man") (U.Var 1))),U.App (U.Con "girl") (U.Con "x")]
    pre_type = U.App (U.Con "man") (U.Con "x")
  in (True,executeWithDNEDepth 3 (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTestNotFound1 :: TestType
piElimTestNotFound1 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Pi (U.Var 2) (U.Var 1) ,U.Type,U.Var 0,U.Type]
    pre_type = U.Var 0
  in (False,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTestNotFound2 :: TestType
piElimTestNotFound2 =
  let
    sigEnv = [("entity",U.Type)]
    varEnv = [U.Type,U.Pi (U.Var 0) (U.Var 1) ,U.Type,U.Var 0,U.Type]
    pre_type = U.Var 2
  in (False,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqIntroTestNotFound :: TestType
eqIntroTestNotFound =
  let
    sigEnv = [("love",U.Pi (U.Con "entity") (U.Pi (U.Con "entity") U.Type)),("man",U.Pi (U.Con "entity") U.Type),("girl",U.Pi (U.Con "entity") U.Type),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = []
    pre_type = U.Eq (U.Type) (U.App (U.App (U.Con "love") (U.Con "y")) (U.Con "x")) (U.App (U.App (U.Con "love") (U.Con "y")) (U.Con "x"))
  in (False,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTest1 :: TestType
eqElimTest1 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Eq (U.Con "entity") (U.Con "x") (U.Con "y"),U.App (U.Con "f") (U.Con "x")]
    pre_type = U.App (U.Con "f") (U.Con "y")
  in (True,executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTest2 :: TestType
eqElimTest2 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.App (U.Con "f") (U.Con "x"),U.Eq (U.Con "entity") (U.Con "x") (U.Var 0),U.Con "entity"]
    pre_type = U.App (U.Con "f") (U.Var 2)
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTest3 :: TestType
eqElimTest3 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.App (U.Con "f") (U.Var 2),U.Eq (U.Con "entity") (U.Var 0) (U.Var 1),U.Con "entity",U.Con "entity"]
    pre_type = U.App (U.Con "f") (U.Var 2)
  in (True,executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTest4 :: TestType
eqElimTest4 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Eq (U.Con "entity") (U.Con "x") (U.Var 0),U.Con "entity",U.App (U.Con "f") (U.Con "x")]
    pre_type = U.App (U.Con "f") (U.Var 1)
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTest5 :: TestType
eqElimTest5 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Eq (U.Con "entity") (U.Var 0) (U.Con "x") ,U.Con "entity",U.App (U.Con "f") (U.Con "x")]
    pre_type = U.App (U.Con "f") (U.Var 1)
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

xy = U.Eq (U.Con "entity") (U.Con"x") (U.Con "y")
yx = U.Eq (U.Con "entity") (U.Con"y") (U.Con "x")
yz = U.Eq (U.Con "entity") (U.Con "y") (U.Con "z")
zy = U.Eq (U.Con "entity") (U.Con "z") (U.Con "y")
xz = U.Eq (U.Con "entity") (U.Con "x") (U.Con "z") 
zx = U.Eq (U.Con "entity") (U.Con "z") (U.Con "x") 

transTest1 :: TestType
transTest1 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [xy,yz]
    pre_type = xz
  in (True,executeWithDNEDepth 3 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest2 :: TestType
transTest2 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [xy,yz]
    pre_type = zx
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest3 :: TestType
transTest3 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [xy,zy]
    pre_type = xz
  in (True,executeWithDNEDepth 2 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest4 :: TestType
transTest4 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [xy,zy]
    pre_type = zx
  in (True,executeWithDNEDepth 2 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest5 :: TestType
transTest5 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [yx,yz]
    pre_type = xz
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest6 :: TestType
transTest6 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [yx,yz]
    pre_type = zx
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest7 :: TestType
transTest7 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [yx,zy]
    pre_type = xz
  in (True,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

transTest8 :: TestType
transTest8 =
  let
    sigEnv = [("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [yx,zy]
    pre_type = zx
  in (True,executeWithDNEDepth 3 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestApp :: TestType
eqElimTestApp =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.App (U.Con "f") (U.Con "y"),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.App (U.Con "f") (U.Con "x")
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestApp2 :: TestType
eqElimTestApp2 =
  let
    sigEnv = [("sister",U.Pi (U.Con "entity") (U.Con "entity")),("family",U.Pi (U.Con "entity") (U.Con "entity")),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.App (U.Con "sister") (U.Con "x"),U.Eq (U.Pi (U.Con "entity") (U.Con "entity")) (U.Con "family") (U.Con "sister")]
    pre_type = U.App (U.Con "family") (U.Con "x")
  in (True,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestSigma1 :: TestType
eqElimTestSigma1 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Sigma (U.App (U.Con "f") (U.Con "x")) (U.App (U.Con "f") (U.Con "x")),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.Sigma (U.App (U.Con "f") (U.Con "x")) (U.App (U.Con "f") (U.Con "y"))
  in (True,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestPi1 :: TestType
eqElimTestPi1 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Pi (U.App (U.Con "f") (U.Con "x")) (U.App (U.Con "f") (U.Con "x")),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.Pi (U.App (U.Con "f") (U.Con "x")) (U.App (U.Con "f") (U.Con "y"))
  in (True,executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestPiNotFound :: TestType
eqElimTestPiNotFound =
  let
    sigEnv = [("z",U.Type),("y",U.Type),("x",U.Type),("entity",U.Type)]
    varEnv = [U.Pi (U.Con "z") (U.Con "x"),U.Eq (U.Type) (U.Con "x") (U.Con "y")]
    pre_type = U.Pi (U.Con "z") (U.Con "y")
  in (False,executeWithDNEDepth 7 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestPi2 :: TestType
eqElimTestPi2 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Pi (U.App (U.Con "f") (U.Con "z")) (U.App (U.Con "f") (U.Con "x")),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.Pi (U.App (U.Con "f") (U.Con "z")) (U.App (U.Con "f") (U.Con "y"))
  in (True,executeWithDNEDepth 5 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestPi3 :: TestType
eqElimTestPi3 =
  let
    sigEnv = [("x",U.Type),("entity",U.Type)]
    varEnv = []
    pre_type = U.Pi (U.Con "x") (U.Con "x")
  in (True,executeWithDNEDepth 7 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestSigmaNotFound :: TestType
eqElimTestSigmaNotFound =
  let
    sigEnv = [("z",U.Type),("y",U.Type),("x",U.Type),("entity",U.Type)]
    varEnv = [U.Sigma (U.Con "x") (U.Pi (U.Con "z") (U.Con "x")),U.Eq (U.Type) (U.Con "x") (U.Con "y")]
    pre_type = U.Sigma (U.Con "x") (U.Pi (U.Con "z") (U.Con "y"))
  in (False,executeWithDNEDepth 7 (U.ProofSearchQuery sigEnv varEnv pre_type))
 
eqElimTestSigma2 :: TestType
eqElimTestSigma2 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("z",U.Con "entity"),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Sigma (U.App (U.Con "f") (U.Con "x")) (U.Pi (U.App (U.Con "f") (U.Con "z")) (U.App (U.Con "f") (U.Con "x"))),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.Sigma (U.App (U.Con "f") (U.Con "x")) (U.Pi (U.App (U.Con "f") (U.Con "z")) (U.App (U.Con "f") (U.Con "y")))
  in (True,executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

eqElimTestNotFound1 :: TestType
eqElimTestNotFound1 =
  let
    sigEnv = [("f",U.Pi (U.Con "entity") U.Type),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Eq (U.Con "entity") (U.Con "x") (U.Var 0),U.Con "entity", U.App (U.Con "f") (U.Con "x")]
    pre_type = U.App (U.Con "f") (U.Con "y")
  in (False,executeWithDNEDepth 4 (U.ProofSearchQuery sigEnv varEnv pre_type))

dneTest1 :: TestType
dneTest1 =
  let
    sigEnv = []
    varEnv = [U.Not $ U.Not (U.Var 0),U.Type]
    pre_type = U.Var 1
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

dneTest2 :: TestType
dneTest2 =
  let
    sigEnv = [("man",U.Pi (U.Con "entity") (U.Type)),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Not $ U.Not (U.App (U.Con "man") (U.Con "y"))]
    pre_type = U.App (U.Con "man") (U.Con "y")
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

dneTest3 :: TestType
dneTest3 =
  let
    sigEnv = [("man",U.Pi (U.Con "entity") (U.Type)),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Not $ U.Not (U.App (U.Con "man") (U.Con "x")),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.App (U.Con "man") (U.Con "x")
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

dneTest4 :: TestType
dneTest4 =
  let
    sigEnv = [("man",U.Pi (U.Con "entity") (U.Type)),("y",U.Con "entity"),("x",U.Con "entity"),("entity",U.Type)]
    varEnv = [U.Not $ U.Not (U.App (U.Con "man") (U.Con "x")),U.Eq (U.Con "entity") (U.Con "x") (U.Con "y")]
    pre_type = U.App (U.Con "man") (U.Con "y")
  in (True,executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

sigmaIntroTest1 :: TestType
sigmaIntroTest1 =
  let
    sigEnv = [("man",U.Pi (U.Con "entity") (U.Type)),("entity",U.Type)]
    varEnv = [U.App (U.Con "man") (U.Var 0),U.Con "entity"]
    pre_type = U.Sigma (U.Con "entity") (U.Con "entity")
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

sigmaIntroTest2 :: TestType
sigmaIntroTest2 =
  let
    sigEnv = [("dog",U.Pi (U.Con "entity") (U.Type)),("love",U.Pi (U.Con "entity") (U.Pi (U.Con "entity") U.Type)),("man",U.Pi (U.Con "entity") (U.Type)),("entity",U.Type)]
    varEnv = [U.App (U.App (U.Con "love") (U.Var 3)) (U.Var 1),U.App (U.Con "dog") (U.Var 0),U.Con "entity",U.App (U.Con "man") (U.Var 0),U.Con "entity"]
    pre_type = U.Sigma (U.Con "entity") (U.Sigma (U.Con "entity") (U.Sigma (U.App (U.Con "man") (U.Var 1)) (U.Sigma (U.App (U.App (U.Con "love") (U.Var 2)) (U.Var 1)) (U.App (U.Con "dog") (U.Var 6)))))
  in (True,executeWithDNEDepth 3 (U.ProofSearchQuery sigEnv varEnv pre_type))

false :: TestType
false =
  let
    sigEnv = []
    varEnv = [U.Type]
    pre_type =  U.Bot
  in  (False,execute (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTest5 :: TestType
piElimTest5 =
  let
    sigEnv = sigEs
    varEnv = [p,U.Pi p q,U.Pi q r]
    pre_type =  r
  in(True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

piElimTest6 :: TestType
piElimTest6 =
  let
    sigEnv = sigEs
    varEnv = [U.Pi (U.Var 2) (U.Var 2),U.Pi (U.Var 2) (U.Var 2),U.Type,U.Type,U.Type]
    pre_type =  U.Pi (U.Var 4) (U.Var 3)
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

sigmaElimTest :: TestType
sigmaElimTest =
  let
    sigEnv = [
                ("taro",U.Entity),
                ("love",U.Pi (U.Entity) (U.Pi U.Entity U.Type))
              ]
    varEnv = [U.Pi (U.Entity) (U.Sigma (U.Entity) (U.App (U.App (U.Con "love") (U.Var 1)) (U.Var 0)))]
    pre_type = U.Sigma (U.Entity) (U.App (U.App (U.Con "love") (U.Con "taro")) (U.Var 0))
  in (True,PB.executeWithDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

sigmaElimTest2 :: PB.TestType
sigmaElimTest2 =
  let
    sigEnv = [  
                ("p",U.Pi U.Entity U.Type),
                ("q",U.Pi U.Entity U.Type),
                ("a",U.Sigma U.Entity (U.App (U.Con "p") (U.Var 0))),
                ("b",U.Sigma U.Entity (U.App (U.Con "q") (U.Var 0)))
              ]
    varEnv = []
    pre_type = U.App (U.Con "p") (U.Proj U.Fst (U.Con "a"))
  in (True,PB.executeWithDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

--  例:a : (x:entity) × p(x)、b : (x:entity) × q(x) を signature に a, b の順で入れると、p(π1 a) の証明が見つかりません(b, a の順なら見つかります)。
sigmaElimTest3 :: PB.TestType
sigmaElimTest3 =
  let
    sigEnv = [  
                ("p",U.Pi U.Entity U.Type),
                ("q",U.Pi U.Entity U.Type),
                ("b",U.Sigma U.Entity (U.App (U.Con "q") (U.Var 0))),
                ("a",U.Sigma U.Entity (U.App (U.Con "p") (U.Var 0)))
              ]
    varEnv = []
    pre_type = U.App (U.Con "p") (U.Proj U.Fst (U.Con "a"))
  in (True,PB.executeWithDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

dneTest5 :: TestType
dneTest5 =
  let
    sigEnv = sigEs
    varEnv = [p,U.Pi q r,U.Pi p (U.Pi (U.Pi q U.Bot) U.Bot)]
    pre_type = r
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointIntroTest1 :: TestType
disjointIntroTest1 =
  let
    sigEnv = sigEs
    varEnv = [p]
    pre_type = U.Disj p q
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointIntroTest2 :: TestType
disjointIntroTest2 =
  let
    sigEnv = sigEs
    varEnv = [q]
    pre_type = U.Disj p q
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointElimTest :: TestType
disjointElimTest =
  let
    sigEnv = sigEs
    varEnv = [U.Disj p q, U.Pi p r, U.Pi q r]
    pre_type = r
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))


disjointTest1 :: TestType
disjointTest1 =
  let
    sigEnv = sigEs
    varEnv = [U.Disj (p) (U.Disj q r)]
    pre_type = U.Disj (U.Disj p q) (r)
  in (True,executeWithDNEDepth 12 (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest2 :: TestType
disjointTest2 =
  let
    sigEnv = sigEs
    varEnv = [U.Disj (U.Disj p q) r]
    pre_type = U.Disj p (U.Disj q r)
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest3 :: TestType
disjointTest3 =
  let
    sigEnv = sigEs
    varEnv = [U.Disj p p]
    pre_type = p
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest4 :: TestType
disjointTest4 =
  let
    sigEnv = sigEs
    varEnv = [p]
    pre_type = U.Disj p p
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest5 :: TestType
disjointTest5 =
  let
    sigEnv = sigEs
    varEnv = [U.Disj p q]
    pre_type = U.Disj q p
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest6 :: TestType
disjointTest6 =
  let
    sigEnv = sigEs
    varEnv = [U.Disj p (U.Disj q r)]
    pre_type = U.Disj q (U.Disj r p)
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest7 :: TestType
disjointTest7 =
  let
    sigEnv = [("yum",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("red",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("m",U.Disj (U.Con "apple") (U.Con "tomato")),("apple",U.Type),("tomato",U.Type)]
    varEnv = [U.Pi (U.Con "apple") (U.App (U.Con "yum") (U.Iota U.Fst (U.Var 0))),U.Pi (U.Con "tomato") (U.App (U.Con "yum") (U.Iota U.Snd (U.Var 0))),U.App (U.Con "yum") (U.Con "m"), U.Pi (U.Con "apple") (U.App (U.Con "red") (U.Iota U.Fst (U.Var 0))),U.Pi (U.Con "tomato") (U.App (U.Con "red") (U.Iota U.Snd (U.Var 0)))]
    pre_type = U.Sigma (U.App (U.Con "red") (U.Con "m")) (U.App (U.Con "yum") (U.Con "m"))
  in (True,PB.executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest8 :: TestType
disjointTest8 =
  let
    sigEnv = [("yum",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("red",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("m",U.Disj (U.Con "apple") (U.Con "tomato")),("apple",U.Type),("tomato",U.Type)]
    varEnv = [U.App (U.Con "yum") (U.Con "m"), U.Pi (U.Con "apple") (U.App (U.Con "red") (U.Iota U.Fst (U.Var 0))),U.Pi (U.Con "tomato") (U.App (U.Con "red") (U.Iota U.Snd (U.Var 0)))]
    pre_type = U.Sigma (U.App (U.Con "red") (U.Con "m")) (U.App (U.Con "yum") (U.Con "m"))
  in (True,PB.executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest9 :: TestType
disjointTest9 =  let
    sigEnv = [("yum",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("red",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("m",U.Disj (U.Con "apple") (U.Con "tomato")),("apple",U.Type),("tomato",U.Type)]
    varEnv = [U.Pi (U.Con "apple") (U.App (U.Con "red") (U.Iota U.Fst (U.Var 0))),U.Pi (U.Con "tomato") (U.App (U.Con "red") (U.Iota U.Snd (U.Var 0)))]
    pre_type = U.Sigma (U.App (U.Con "red") (U.Con "m")) (U.App (U.Con "yum") (U.Con "m"))
  in (False,PB.executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointTest10 :: TestType
disjointTest10 =  let
    sigEnv = [("yum",U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type),("m",U.Disj (U.Con "apple") (U.Con "tomato")),("apple",U.Type),("tomato",U.Type)]
    varEnv = [U.App (U.Con "yum") (U.Con "m"), U.Pi (U.Con "apple") (U.App (U.Var 2) (U.Iota U.Fst (U.Var 0))),U.Pi (U.Con "tomato") (U.App (U.Var 1) (U.Iota U.Snd (U.Var 0))),U.Pi (U.Disj (U.Con "apple") (U.Con "tomato")) U.Type]
    pre_type = U.Sigma (U.App (U.Con "yum") (U.Con "m")) (U.App (U.Var 4) (U.Con "m"))
  in (True,PB.executeWithDNEDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

sigPQ :: U.Signature
sigPQ = [("Q",U.Pi (U.Con "entity") U.Type),("P",U.Pi (U.Con "entity") U.Type),("p",U.Type),("entity",U.Type)]

predP :: Int -> U.Preterm
predP i = U.App (U.Con "P") (U.Var i)

predQ :: Int -> U.Preterm
predQ i = U.App (U.Con "Q") (U.Var i)

-- | forall x. (P x \/ Q x) -> (Q x \/ P x)
disjVarResult :: U.Preterm
disjVarResult = U.Pi (U.Con "entity") (U.Pi (U.Disj (predP 0) (predQ 0)) (U.Disj (predQ 1) (predP 1)))

-- Intuitionistic, so that dne cannot turn the result type into the constant bottom.
disjointVarResultTest :: TestType
disjointVarResultTest = (True,executeWithEFQDepth 9 (U.ProofSearchQuery sigPQ [] disjVarResult))

-- | forall x. (P x \/ Q x) -> (P x -> p) -> (Q x -> p) -> p
disjointVarDisjTest :: TestType
disjointVarDisjTest =
  let
    pre_type = U.Pi (U.Con "entity") (U.Pi (U.Disj (predP 0) (predQ 0)) (U.Pi (U.Pi (predP 1) p) (U.Pi (U.Pi (predQ 2) p) p)))
  in (True,executeWithEFQDepth 9 (U.ProofSearchQuery sigPQ [] pre_type))

disjointVarResultClassicalTest :: TestType
disjointVarResultClassicalTest = (True,executeWithDNE (U.ProofSearchQuery sigPQ [] disjVarResult))

-- | h : (Sigma y:entity)(Sigma x:entity) P x, f : (Pi u:(Sigma x:entity) P x) Q (fst u) |- Q (fst (snd h))
-- The search finds f (snd h) only if sigmaIntro takes the projection snd h as a clue.
sigmaProjArgTest :: TestType
sigmaProjArgTest =
  let
    varEnv = [U.Pi (U.Sigma (U.Con "entity") (predP 0)) (U.App (U.Con "Q") (U.Proj U.Fst (U.Var 0))),U.Sigma (U.Con "entity") (U.Sigma (U.Con "entity") (predP 0))]
    pre_type = U.App (U.Con "Q") (U.Proj U.Fst (U.Proj U.Snd (U.Var 1)))
  in (True,executeWithEFQDepth 9 (U.ProofSearchQuery sigPQ varEnv pre_type))

-- | h : (Sigma y:entity)(Sigma x:entity) P x |- snd h : (Sigma x:entity) P x
sigmaProjTermTest :: TestType
sigmaProjTermTest =
  let
    varEnv = [U.Sigma (U.Con "entity") (U.Sigma (U.Con "entity") (predP 0))]
    pre_type = U.Sigma (U.Con "entity") (predP 0)
  in (True,executeWithTerm 9 (U.ProofSearchQuery sigPQ varEnv pre_type) (U.Proj U.Snd (U.Var 0)))

-- | h1 : P a \/ Q a |- (a, unpack(h1, ...)) : (Sigma x:entity)(Sigma y:entity) (Q x \/ P y)
-- The pair has two members for three in the flattened Sigma, and its tail is a case.
sigmaCaseTailTermTest :: TestType
sigmaCaseTailTermTest =
  let
    a = U.Con "a"
    sigEnv = ("a",U.Con "entity") : sigPQ
    varEnv = [U.Disj (U.App (U.Con "P") a) (U.App (U.Con "Q") a)]
    pre_type = U.Sigma (U.Con "entity") (U.Sigma (U.Con "entity") (U.Disj (predQ 1) (predP 0)))
    motive = U.Sigma (U.Con "entity") (U.Disj (U.App (U.Con "Q") a) (predP 0))
    term = U.Pair a (U.Unpack (U.Lam motive) (U.Var 0) (U.Lam (U.Pair a (U.Iota U.Snd (U.Var 0)))) (U.Lam (U.Pair a (U.Iota U.Fst (U.Var 0)))))
  in (True,executeWithTerm 9 (U.ProofSearchQuery sigEnv varEnv pre_type) term)

disjointArrowTest :: TestType
disjointArrowTest =
  let
    sigEnv = ("x",U.Type):sigEs
    varEnv = [U.Pi p (U.Disj q r),U.Pi q (U.Con "x"),U.Pi r (U.Con "x"),p]
    pre_type = (U.Con "x")
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

disjointArrowNotFoundTest :: TestType
disjointArrowNotFoundTest =
  let
    sigEnv = ("x",U.Type):sigEs
    varEnv = [U.Pi p (U.Disj q r),U.Pi q (U.Con "x"),U.Pi r (U.Con "x")]
    pre_type = (U.Con "x")
  in (False,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

nestedDisjunction :: TestType
nestedDisjunction =
  let
    sigEnv = ("x",U.Type):sigEs
    varEnv = [U.Pi r (U.Con "x"),U.Pi q (U.Con "x"),U.Pi p (U.Con "x"),U.Disj (U.Disj p q) r]
    pre_type = (U.Con "x")
  in (True,executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

-- 選言の除去（+E）で仮定の巻き込みと同じ型の選言を区別する問題（lightblue fix356 / issue #356）
-- varEnv は先頭ほど新しい仮定（先頭の Var 0 が次の要素を指す）

-- | 仮定の型に選言の項 u が現れる問題
-- DTS では unpack_{\x. Q(x) -> C} u (λa. l1 a) (λb. l2 b) (h) : C で証明できる
disjointElimDependentHypTest :: TestType
disjointElimDependentHypTest =
  let
    aOrB = U.Disj (U.Con "A") (U.Con "B")
    sigEnv =
      [ ("A", U.Type), ("B", U.Type), ("C", U.Type)
      , ("Q", U.Pi aOrB U.Type)
      ]
    varEnv =
      [ U.Pi (U.Con "B") (U.Pi (U.App (U.Con "Q") (U.Iota U.Snd (U.Var 0))) (U.Con "C"))   -- l2 : (b:B) -> Q(ι2 b) -> C
      , U.Pi (U.Con "A") (U.Pi (U.App (U.Con "Q") (U.Iota U.Fst (U.Var 0))) (U.Con "C"))   -- l1 : (a:A) -> Q(ι1 a) -> C
      , U.App (U.Con "Q") (U.Var 0)                                                         -- h : Q(u)
      , aOrB                                                                                -- u : A + B
      ]
    pre_type = U.Con "C"
  in (True, executeWithDepth 9 (U.ProofSearchQuery sigEnv varEnv pre_type))

-- | 同じ型の選言を 2 つ持つ問題（u1, u2 : A + B）．両方を割る必要がある
disjointElimSameTypeTwoTest :: TestType
disjointElimSameTypeTwoTest = (True, executeWithDepth 9 (disjointSameTypeQuery True))

-- | 上の問題から B, B の組（f4）を除いたもの．証明できないでほしい
disjointElimSameTypeTwoMissingTest :: TestType
disjointElimSameTypeTwoMissingTest = (False, executeWithDepth 9 (disjointSameTypeQuery False))

disjointSameTypeQuery :: Bool -> U.ProofSearchQuery
disjointSameTypeQuery full =
  let
    a = U.Con "A"
    b = U.Con "B"
    c = U.Con "C"
    sigEnv = [ ("A", U.Type), ("B", U.Type), ("C", U.Type) ]
    fs =
      [ U.Pi a (U.Pi a c)   -- f1 : A -> A -> C
      , U.Pi a (U.Pi b c)   -- f2 : A -> B -> C
      , U.Pi b (U.Pi a c)   -- f3 : B -> A -> C
      ]
      ++ (if full then [U.Pi b (U.Pi b c)] else [])   -- f4 : B -> B -> C
    varEnv = fs ++ [U.Disj a b, U.Disj a b]   -- u2, u1 : A + B
  in U.ProofSearchQuery sigEnv varEnv c

-- | 同じ型の選言 u1, u2 を，それぞれ仮定を巻き込んで両方割る必要がある問題
disjointElimSameTypeDependentTest :: TestType
disjointElimSameTypeDependentTest =
  let
    aOrB = U.Disj (U.Con "A") (U.Con "B")
    q t = U.App (U.Con "Q") t
    r t = U.App (U.Con "R") t
    sigEnv =
      [ ("A", U.Type), ("B", U.Type), ("C", U.Type), ("D", U.Type)
      , ("Q", U.Pi aOrB U.Type), ("R", U.Pi aOrB U.Type)
      ]
    -- 先頭ほど新しい．h1 の文脈 [u2,u1] で u1 = Var 1，h2 の文脈 [h1,u2,u1] で u2 = Var 1
    varEnv =
      [ U.Pi (U.Con "B") (U.Pi (r (U.Iota U.Snd (U.Var 0))) (U.Pi (U.Con "D") (U.Con "C")))  -- m2
      , U.Pi (U.Con "A") (U.Pi (r (U.Iota U.Fst (U.Var 0))) (U.Pi (U.Con "D") (U.Con "C")))  -- m1
      , U.Pi (U.Con "B") (U.Pi (q (U.Iota U.Snd (U.Var 0))) (U.Con "D"))                    -- k2
      , U.Pi (U.Con "A") (U.Pi (q (U.Iota U.Fst (U.Var 0))) (U.Con "D"))                    -- k1
      , r (U.Var 1)                                                                         -- h2 : R(u2)
      , q (U.Var 1)                                                                         -- h1 : Q(u1)
      , aOrB                                                                                -- u2
      , aOrB                                                                                -- u1
      ]
  in (True, executeWithDepth 12 (U.ProofSearchQuery sigEnv varEnv (U.Con "C")))
