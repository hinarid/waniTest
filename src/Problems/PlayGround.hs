{-# LANGUAGE OverloadedStrings #-}
module Problems.PlayGround (
  yes,yesIO
)
where
import qualified DTS.DTTdeBruijn as U
import qualified ProblemBase as PB
import qualified Data.Either as E
import qualified DTS.Prover.Wani.Arrowterm as A

yes :: [PB.TestType]
yes = [sigmaIntroTest1]

yesIO :: [IO PB.TestType]
yesIO = [testOracle]

sigmaIntroTest1 :: PB.TestType
sigmaIntroTest1 =
  let
    sigEnv = [("man",U.Pi (U.Con "entity") (U.Type)),("entity",U.Type)]
    varEnv = [U.App (U.Con "man") (U.Var 0),U.Con "entity"]
    pre_type = U.Sigma (U.Con "entity") (U.Con "entity")
  in (True,PB.executeWithDNE (U.ProofSearchQuery sigEnv varEnv pre_type))

testYes :: PB.TestType
testYes =
  let
    sigEnv = [
                ("taro",U.Entity),
                ("love",U.Pi (U.Entity) (U.Pi U.Entity U.Type))
              ]
    varEnv = [U.Pi (U.Entity) (U.Sigma (U.Entity) (U.App (U.App (U.Con "love") (U.Var 1)) (U.Var 0)))]
    pre_type = U.Sigma (U.Entity) (U.App (U.App (U.Con "love") (U.Con "taro")) (U.Var 0))
  in (True,PB.executeWithDepth 6 (U.ProofSearchQuery sigEnv varEnv pre_type))

profsigEs = [
  ("woman",U.Pi U.Entity (U.Pi U.Entity U.Type)),
  ("reportTo",U.Pi U.Entity (U.Pi U.Entity (U.Pi U.Entity U.Type))),
  ("faculty",U.Pi U.Entity (U.Pi U.Entity U.Type)),
  ("professor",U.Pi U.Entity (U.Pi U.Entity U.Type)),
  ("AP",U.Pi U.Entity (U.Pi U.Entity U.Type)),
  ("attend",U.Pi U.Entity (U.Pi U.Entity (U.Pi U.Entity U.Type))),
  ("meeting",U.Pi U.Entity (U.Pi U.Entity U.Type)),
  ("ap",U.Pi U.Entity (U.Pi U.Entity (U.Pi (U.App (U.App (U.Con "AP") (U.Var 0)) (U.Var 1)) (U.App (U.App (U.Con "woman") (U.Var 1)) (U.Var 2))))),
  ("p",U.Pi U.Entity (U.Pi U.Entity (U.Pi (U.App (U.App (U.Con "professor") (U.Var 0)) (U.Var 1)) (U.App (U.App (U.Con "woman") (U.Var 1)) (U.Var 2)))))
  ]


q623' :: PB.TestType
q623' =
  let
    sigEnv = profsigEs
    varEnv =  [ U.Sigma (U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "professor") (U.Var 1)) (U.Var 0)) (U.Top)))) (U.Sigma (U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "meeting") (U.Var 1)) (U.Var 0)) (U.Top)))) (U.Sigma (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "attend") (U.Proj U.Fst (U.Var 1))) (U.Proj U.Fst (U.Var 2))) (U.Var 0))) (U.Top))),
                -- U.Disj 
                --   (U.Sigma 
                --     (U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "professor") (U.Var 1)) (U.Var 0)) (U.Top)))) 
                --       (U.Sigma (U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "meeting") (U.Var 1)) (U.Var 0)) (U.Top)))) 
                --         (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.App (U.Con "attend") (U.Proj U.Fst (U.Var 1))) (U.Proj U.Fst (U.Var 2))) (U.Var 0)) (U.Top))))
                --   )
                --   (U.Sigma 
                --     (U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "AP") (U.Var 1)) (U.Var 0)) (U.Top)))) 
                --       (U.Sigma (U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "meeting") (U.Var 1)) (U.Var 0)) (U.Top)))) 
                --         (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.App (U.Con "attend") (U.Proj U.Fst (U.Var 1))) (U.Proj U.Fst (U.Var 2))) (U.Var 0)) (U.Top))))
                --   ),
                U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.Sigma (U.App (U.App (U.Con "faculty") (U.Var 1)) (U.Var 0)) (U.Top))),
                U.Entity
              ]
    pre_type = U.Sigma (U.Entity) (U.Sigma (U.Entity) (U.App (U.App (U.Con "woman") (U.Var 1)) (U.Var 0)))
  in (True,PB.executeWithDepth 9 (U.ProofSearchQuery sigEnv varEnv pre_type))

testOracle :: IO PB.TestType
testOracle = 
  U.loadProofSearchQuery "/Users/daidohinari/Downloads/Alien_juice.bin"
  >>= \rightQuery -> 
    case head $ E.rights [rightQuery] of
      U.ProofSearchQuery sigEnv varEnv pre_type -> 
          return (True,PB.executeWithOracle 5 (U.ProofSearchQuery sigEnv varEnv pre_type))
      _ -> return (False,PB.executeWithOracle 0 (U.ProofSearchQuery [] [] U.Bot))
