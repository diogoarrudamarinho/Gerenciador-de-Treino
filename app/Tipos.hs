module Tipos where

data NivelExperiencia = Iniciante | Intermediario | Avancado
  deriving (Show, Eq)

data DiaDaSemana = Segunda | Terca | Quarta | Quinta | Sexta | Sabado | Domingo
  deriving (Show, Eq)

data Usuario = Usuario 
  { nome            :: String
  , idade           :: Int
  , peso            :: Double      
  , altura          :: Double      
  , percGordura     :: Double     
  , nivel           :: NivelExperiencia
  , diasDisponiveis :: [DiaDaSemana]
  } deriving (Show)

data GrupoMuscular = Peito | Costas | Perna | Ombro | Braco
  deriving (Show, Eq)

data ExercicioCatalogo = ExercicioCatalogo
  { nomeExercicioCatalogo :: String
  , grupoMuscularCatalogo :: GrupoMuscular
  , pesoBase              :: Double      
  } deriving (Show, Eq)

data Exercicio = Exercicio
  { nomeExercicio :: String
  , grupoMuscular :: GrupoMuscular
  , series        :: Int         
  , repeticoes    :: Int         
  , carga         :: Double      
  } deriving (Show, Eq)

data TreinoDiario = TreinoDiario
  { diaDaSemana   :: DiaDaSemana
  , focosDoDia    :: [GrupoMuscular]  
  , exercicios    :: [Exercicio]     
  } deriving (Show)

type PlanoSemanal = [TreinoDiario]

data PlanoDeTreino = PlanoDeTreino
  { rotinaSemanal     :: PlanoSemanal
  , recomendacaoExtra :: String        
  } deriving (Show)