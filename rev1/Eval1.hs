module Eval1 (eval, evalProgram, renderGraph, validateProgram) where

import AST
import Data.List (intercalate, nub)
import System.IO (writeFile)
import System.IO.Unsafe (unsafePerformIO)

-- Estado para valores numericos
type State = [(Variable, Double)]
type TypeMap = [(Variable, Tipo)]

-- Crea el estado inicial vacío para un programa.
initState :: State
initState = []

-- Valida que el programa sea consistente antes de ejecutarlo.
validateProgram :: Program -> Either String Program
validateProgram (Program decls asigs comm) =
  let declNames = map declName decls -- ["x", "y", ...]
      declMap = map (\d -> (declName d, d)) decls -- [("x", DeclConector "x"), ("y", DeclEslinga "y"), ...]
      duplicateNames = findDuplicates declNames
      state = evalAsigs asigs initState
      typeMap = asigTypeMap state asigs
  in if not (null duplicateNames)
      then Left ("Hay declaraciones duplicadas: " ++ intercalate ", " duplicateNames)
      else do
        validateAsigs declMap asigs -- Revisa que las asignaciones tengan tipos compatibles con las declaraciones.
        validateAsigVars declNames asigs -- Revisa que todas las variables usadas en asignaciones estén declaradas.
        validateCommWithTypeMap declNames declMap typeMap comm
        Right (Program decls asigs comm)

-- Busca el tipo de una variable dentro del mapa de tipos.
lookupType :: Variable -> TypeMap -> Maybe Tipo
lookupType = lookup

-- Indica si una variable tiene tipo percha.
isPerchaType :: Variable -> TypeMap -> Bool
isPerchaType var typeMap = case lookupType var typeMap of
                                Just (Percha _) -> True
                                _ -> False

-- Indica si una variable es de tipo gancho o grillete.
isGanchoOrGrilleteType :: Variable -> TypeMap -> Bool
isGanchoOrGrilleteType var typeMap = case lookupType var typeMap of
                                          Just (Gancho _) -> True
                                          Just (Grillete _) -> True
                                          _ -> False

-- Verifica si un tipo es una eslinga.
isEslingaType :: Tipo -> Bool
isEslingaType (Cadena _) = True
isEslingaType (Sintetica _) = True
isEslingaType _ = False

-- Verifica si un tipo es un conector.
isConectorType :: Tipo -> Bool
isConectorType (Gancho _) = True
isConectorType (Grillete _) = True
isConectorType (Percha _) = True
isConectorType _ = False

-- Busca el valor actual de una variable en el estado.
lookfor :: Variable -> State -> Double
lookfor var [] = 0
lookfor var ((x, y):xs) | var == x = y
                        | otherwise = lookfor var xs

-- Actualiza el valor de una variable o la agrega si no existe.
update :: Variable -> Double -> State -> State
update var valor [] = [(var, valor)]
update var valor ((x, y):xs) | var == x = (var, valor):xs
                             | otherwise = (x, y) : update var valor xs

-- Ejecuta un programa validando primero su estructura y luego evaluando las asignaciones y el comando principal.
evalProgram :: Program -> State
evalProgram program = case validateProgram program of
  Left err -> error err
  Right (Program _ asigs comm) ->
    let st0 = evalAsigs asigs initState
        typeMap = makeTypeMap asigs
        (finalState, _) = evalCommWithTypeMap comm st0 typeMap
    in finalState

-- Aplica secuencialmente una lista de asignaciones sobre un estado inicial.
evalAsigs :: [Asig] -> State -> State
evalAsigs [] st = st
evalAsigs (a:as) st = evalAsigs as (evalAsig st a)

-- Construye un mapa de tipos a partir de las asignaciones declaradas.
makeTypeMap :: [Asig] -> TypeMap
makeTypeMap [] = []
makeTypeMap (Asig var tipo : as) = (var, tipo) : makeTypeMap as

-- Evalúa una asignación individual y devuelve el estado actualizado.
evalAsig :: State -> Asig -> State
evalAsig st (Asig var tipo) = update var (evalTipo tipo st) st



-- Genera un mapa de tipos a partir de asignaciones ya resueltas.
asigTypeMap :: State -> [Asig] -> TypeMap
asigTypeMap _ [] = []
asigTypeMap state (Asig var tipo:as) = (var, resolveTipo state tipo) : asigTypeMap state as

-- Revisa cada asignación para verificar que su tipo sea compatible con la declaración.
validateAsigs :: [(String, Decl)] -> [Asig] -> Either String ()
validateAsigs _ [] = Right ()
validateAsigs declMap (a:as) = do validateAsigType declMap a
                                  validateAsigs declMap as

-- Verifica que todas las variables usadas en asignaciones hayan sido declaradas.
validateAsigVars :: [String] -> [Asig] -> Either String ()
validateAsigVars _ [] = Right ()
validateAsigVars declNames (Asig var _:as) = do validateVariable declNames var
                                                validateAsigVars declNames as

-- Busca nombres repetidos dentro de una lista de declaraciones.
findDuplicates :: [String] -> [String]
findDuplicates [] = []
findDuplicates (x:xs) | x `elem` xs = x : findDuplicates (filter (/= x) xs)
                      | otherwise = findDuplicates xs

-- Obtiene el nombre de una declaración.
declName :: Decl -> String
declName (DeclConector x) = x
declName (DeclEslinga x) = x
declName (DeclCarga x) = x

-- Comprueba que una variable esté declarada antes de ser usada.
validateVariable :: [String] -> String -> Either String ()
validateVariable declNames var = if var `elem` declNames
                                 then Right ()
                                 else Left ("La variable '" ++ var ++ "' debe declararse antes de usarse.")

-- Reemplaza variables en un tipo por sus valores actuales en el estado.
resolveTipo :: State -> Tipo -> Tipo
resolveTipo st (Gancho e) = Gancho (resolveDoubleExp st e)
resolveTipo st (Grillete e) = Grillete (resolveDoubleExp st e)
resolveTipo st (Percha e) = Percha (resolveDoubleExp st e)
resolveTipo st (Cadena e) = Cadena (resolveDoubleExp st e)
resolveTipo st (Sintetica e) = Sintetica (resolveDoubleExp st e)
resolveTipo st (TipoExpr e) = TipoExpr (resolveDoubleExp st e)

-- Evalúa una expresión numérica sustituyendo cada variable por su valor del estado.
resolveDoubleExp :: State -> DoubleExp -> DoubleExp
resolveDoubleExp _ (Const valor) = Const valor
resolveDoubleExp st (Var variable) = Const (lookfor variable st)
resolveDoubleExp st (UMinus e) = UMinus (resolveDoubleExp st e)
resolveDoubleExp st (Plus e1 e2) = Plus (resolveDoubleExp st e1) (resolveDoubleExp st e2)
resolveDoubleExp st (Minus e1 e2) = Minus (resolveDoubleExp st e1) (resolveDoubleExp st e2)
resolveDoubleExp st (Times e1 e2) = Times (resolveDoubleExp st e1) (resolveDoubleExp st e2)
resolveDoubleExp st (Div e1 e2) = Div (resolveDoubleExp st e1) (resolveDoubleExp st e2)

-- Confirma que una asignación respeta el tipo permitido por la declaración de la variable.
validateAsigType :: [(String, Decl)] -> Asig -> Either String ()
validateAsigType declMap (Asig var tipo) =
  case lookup var declMap of
    Just (DeclEslinga _) ->
      case tipo of
        Cadena _ -> Right ()
        Sintetica _ -> Right ()
        _ -> Left ("La variable '" ++ var ++ "' está declarada como eslinga y solo puede tener tipo cadena o sintetica.")
    Just (DeclConector _) ->
      case tipo of
        Gancho _ -> Right ()
        Grillete _ -> Right ()
        Percha _ -> Right ()
        _ -> Left ("La variable '" ++ var ++ "' está declarada como conector y solo puede tener tipo gancho, grillete o percha.")
    Just (DeclCarga _) -> Right ()
    Nothing -> Left ("La variable '" ++ var ++ "' debe declararse antes de usarse.")

-- Valida un comando y devuelve unit si es correcto.
validateComm :: [String] -> [(String, Decl)] -> TypeMap -> Comm -> Either String ()
validateComm declNames declMap typeMap comm = do _ <- validateCommWithTypeMap declNames declMap typeMap comm
                                                 return ()

-- Valida un comando y actualiza el mapa de tipos según lo que se asigne en un each.
validateCommWithTypeMap :: [String] -> [(String, Decl)] -> TypeMap -> Comm -> Either String TypeMap
validateCommWithTypeMap declNames declMap typeMap Skip = Right typeMap
validateCommWithTypeMap declNames declMap typeMap Draw = Right typeMap
validateCommWithTypeMap declNames declMap typeMap (Let var exp) = do validateVariable declNames var
                                                                     validateDoubleExp declNames exp
                                                                     Right typeMap
validateCommWithTypeMap declNames declMap typeMap (Each vars tipo) = do validateEachVariables declNames vars
                                                                        validateEachAsigns declMap vars tipo
                                                                        let eachState = evalAsigs (map (\var -> Asig var tipo) vars) initState
                                                                            resolvedTipo = resolveTipo eachState tipo --arma mapa de tipos del each
                                                                        Right (updateEachTypeInValidation vars resolvedTipo typeMap)
validateCommWithTypeMap declNames declMap typeMap (Seq c1 c2) = do typeMap1 <- validateCommWithTypeMap declNames declMap typeMap c1
                                                                   validateCommWithTypeMap declNames declMap typeMap1 c2
validateCommWithTypeMap declNames declMap typeMap (Cond b c1 c2) = do validateBoolExp declNames b
                                                                      validateComm declNames declMap typeMap c1
                                                                      validateComm declNames declMap typeMap c2
                                                                      Right typeMap
validateCommWithTypeMap declNames declMap typeMap (Repeat c b) = do validateComm declNames declMap typeMap c
                                                                    validateBoolExp declNames b
                                                                    Right typeMap
validateCommWithTypeMap declNames declMap typeMap (Connect g ramas) = do validateConnect declNames declMap typeMap g ramas
                                                                         Right typeMap

-- Verifica que cada variable usada en un each esté declarada.
validateEachVariables :: [String] -> [Variable] -> Either String ()
validateEachVariables _ [] = Right ()
validateEachVariables declNames (var:vars) = do validateVariable declNames var
                                                validateEachVariables declNames vars

-- Valida que todas las variables del each tengan un tipo compatible con la asignación.
validateEachAsigns :: [(String, Decl)] -> [Variable] -> Tipo -> Either String ()
validateEachAsigns _ [] _ = Right ()
validateEachAsigns declMap (var:vars) tipo = do validateAsigType declMap (Asig var tipo)
                                                validateEachAsigns declMap vars tipo

-- Actualiza el mapa de tipos con las variables generadas por un each durante la validación.
updateEachTypeInValidation :: [Variable] -> Tipo -> TypeMap -> TypeMap
updateEachTypeInValidation [] _ typeMap = typeMap
updateEachTypeInValidation (var:vars) tipo typeMap = updateEachTypeInValidation vars tipo (updateTypeMap var tipo typeMap)

-- Agrega o reemplaza una variable en el mapa de tipos.
updateTypeMap :: Variable -> Tipo -> TypeMap -> TypeMap
updateTypeMap var tipo [] = [(var, tipo)]
updateTypeMap var tipo ((x, y):xs)
  | var == x = (var, tipo):xs
  | otherwise = (x, y) : updateTypeMap var tipo xs

-- Valida un comando Connect y sus ramas para asegurar la estructura correcta.
validateConnect :: [String] -> [(String, Decl)] -> TypeMap -> Variable -> [Rama] -> Either String ()
validateConnect declNames declMap typeMap g ramas = do
  validateVariable declNames g
  validateConnectVariableTypes typeMap (g : collectConnectVariables ramas)
  case lookupType g typeMap of
    Just (Gancho _) -> Right ()
    Just _ -> Left ("El nodo raíz '" ++ g ++ "' debe ser de tipo gancho.")
    Nothing -> Left ("El nodo raíz '" ++ g ++ "' debe tener asignado el tipo gancho.")
  validateRamas declMap declNames typeMap ramas --valida que las ramas cumplan con eslinga conector y elinga carga
  validatePerchaLevelConsistency typeMap ramas
  validateResistanceSupport typeMap g ramas

-- Reúne las variables que aparecen en las ramas de un Connect.
collectConnectVariables :: [Rama] -> [Variable]
collectConnectVariables [] = []
collectConnectVariables (R (En eslinga) conector ramas:rest) =
  eslinga : conector : collectConnectVariables ramas ++ collectConnectVariables rest
collectConnectVariables (R SinEslinga conector ramas:rest) =
  conector : collectConnectVariables ramas ++ collectConnectVariables rest
collectConnectVariables (Rc eslinga carga:rest) =
  eslinga : carga : collectConnectVariables rest

-- Informa si una variable usada en el grafo no recibió ningún tipo.
validateConnectVariableTypes :: TypeMap -> [Variable] -> Either String ()
validateConnectVariableTypes typeMap variables =
  case findMissingConnectType typeMap (nub variables) of
    Nothing -> Right ()
    Just var -> Left ("La variable '" ++ var ++ "' se usa en el connect pero no se le asignó un tipo.")

-- Busca la primera variable de Connect que no tenga tipo asignado.
findMissingConnectType :: TypeMap -> [Variable] -> Maybe Variable
findMissingConnectType _ [] = Nothing
findMissingConnectType typeMap (var:vars) =
  case lookupType var typeMap of
    Nothing -> Just var
    Just _ -> findMissingConnectType typeMap vars

-- Comprueba recursivamente las resistencias de la raíz, los conectores y las eslingas.
validateResistanceSupport :: TypeMap -> Variable -> [Rama] -> Either String ()
validateResistanceSupport typeMap root ramas = do
  let load = sumRamasLoad typeMap ramas
  validateNodeResistance typeMap root load
  validateRamasResistance typeMap ramas

validateRamasResistance :: TypeMap -> [Rama] -> Either String ()
validateRamasResistance typeMap [] = Right ()
validateRamasResistance typeMap (rama:rest) = do
  validateRamaResistance typeMap rama
  validateRamasResistance typeMap rest

validateRamaResistance :: TypeMap -> Rama -> Either String ()
validateRamaResistance typeMap (Rc eslinga carga) = do
  validateNodeResistance typeMap eslinga (loadOfNode typeMap carga)
  validateRamasResistance typeMap []
validateRamaResistance typeMap (R enlace conector ramas) = do
  let load = sumRamasLoad typeMap ramas
  case enlace of
    En eslinga -> do
      validateNodeResistance typeMap eslinga load
      validateNodeResistance typeMap conector load
    SinEslinga -> validateNodeResistance typeMap conector load
  validateRamasResistance typeMap ramas

-- Suma las cargas TipoExpr que aparecen en las hojas descendentes de una rama.
sumRamasLoad :: TypeMap -> [Rama] -> Double
sumRamasLoad typeMap ramas = sum (map (ramaLoad typeMap) ramas)

ramaLoad :: TypeMap -> Rama -> Double
ramaLoad typeMap (Rc _ carga) = loadOfNode typeMap carga
ramaLoad typeMap (R _ _ ramas) = sumRamasLoad typeMap ramas

loadOfNode :: TypeMap -> Variable -> Double
loadOfNode typeMap var =
  case lookupType var typeMap of
    Just (TipoExpr exp) -> evalResistanceExp typeMap exp
    _ -> 0

-- Extrae la resistencia de un tipo y evalúa expresiones que puedan referirse a variables.
nodeResistance :: TypeMap -> Variable -> Maybe Double
nodeResistance typeMap var =
  case lookupType var typeMap of
    Just (Gancho exp) -> Just (evalResistanceExp typeMap exp)
    Just (Grillete exp) -> Just (evalResistanceExp typeMap exp)
    Just (Percha exp) -> Just (evalResistanceExp typeMap exp)
    Just (Cadena exp) -> Just (evalResistanceExp typeMap exp)
    Just (Sintetica exp) -> Just (evalResistanceExp typeMap exp)
    Just (TipoExpr exp) -> Just (evalResistanceExp typeMap exp)
    _ -> Nothing

validateNodeResistance :: TypeMap -> Variable -> Double -> Either String ()
validateNodeResistance typeMap var required =
  case nodeResistance typeMap var of
    Just resistance ->
      if resistance + 1e-9 >= required
        then Right ()
        else Left ("El nodo '" ++ var ++ "' tiene resistencia insuficiente: requiere " ++
                   formatCoord required ++ " tn y tiene resistencia " ++
                   formatCoord resistance ++ " tn.")
    Nothing -> Right ()

evalResistanceExp :: TypeMap -> DoubleExp -> Double
evalResistanceExp typeMap (Const value) = value
evalResistanceExp typeMap (Var var) =
  case nodeResistance typeMap var of
    Just value -> value
    Nothing -> 0
evalResistanceExp typeMap (UMinus exp) = -(evalResistanceExp typeMap exp)
evalResistanceExp typeMap (Plus e1 e2) = evalResistanceExp typeMap e1 + evalResistanceExp typeMap e2
evalResistanceExp typeMap (Minus e1 e2) = evalResistanceExp typeMap e1 - evalResistanceExp typeMap e2
evalResistanceExp typeMap (Times e1 e2) = evalResistanceExp typeMap e1 * evalResistanceExp typeMap e2
evalResistanceExp typeMap (Div e1 e2) = evalResistanceExp typeMap e1 / evalResistanceExp typeMap e2

-- Valida una rama individual de la estructura del grafo.
validateRama :: [(String, Decl)] -> [String] -> TypeMap -> Rama -> Either String ()
validateRama declMap declNames typeMap (Rc a b) = do  validateVariable declNames a
                                                      validateVariable declNames b
                                                      case lookupType a typeMap of
                                                        Just t | isEslingaType t ->
                                                          case lookup b declMap of
                                                            Just (DeclCarga _) -> Right ()
                                                            _ -> case lookupType b typeMap of
                                                                  Just t2 | isCargaTipo t2 -> Right ()
                                                                  _ -> Left "La rama hoja debe tener el último nodo con tipo de carga."
                                                        _ -> Left "La rama hoja debe empezar con un nodo de tipo eslinga."
validateRama declMap declNames typeMap (R enlace p rs) = do  case enlace of
                                                              SinEslinga ->
                                                                case lookupType p typeMap of
                                                                  Just t | isPerchaTipo t -> validateRamas declMap declNames typeMap rs
                                                                  _ -> Left "Cuando no hay eslinga, el siguiente nodo debe ser de tipo percha."
                                                              En e -> do
                                                                validateVariable declNames e
                                                                case lookupType e typeMap of
                                                                  Just t | isEslingaType t ->
                                                                    case lookupType p typeMap of
                                                                      Just t2 | isConectorType t2 -> validateRamas declMap declNames typeMap rs
                                                                      _ -> Left "La rama intermedia debe continuar con un nodo de tipo conector."
                                                                  _ -> Left "La rama intermedia debe empezar en un nodo de tipo eslinga."

-- Determina si un tipo representa una carga.
isCargaTipo :: Tipo -> Bool
isCargaTipo (Cadena _) = False
isCargaTipo (Sintetica _) = False
isCargaTipo (Gancho _) = False
isCargaTipo (Grillete _) = False
isCargaTipo (Percha _) = False
isCargaTipo (TipoExpr _) = True

-- Determina si un tipo es una percha.
isPerchaTipo :: Tipo -> Bool
isPerchaTipo (Percha _) = True
isPerchaTipo _ = False

-- Valida una lista de ramas posicionadas en un mismo nivel.
validateRamas :: [(String, Decl)] -> [String] -> TypeMap -> [Rama] -> Either String ()
validateRamas _ _ _ [] = Right ()
validateRamas declMap declNames typeMap (r:rs) = do validateRama declMap declNames typeMap r
                                                    validateRamas declMap declNames typeMap rs

-- Evalúa el valor numérico de un tipo concreto en el estado actual.
evalTipo :: Tipo -> State -> Double
evalTipo (Gancho e) st = evalIntExp e st
evalTipo (Grillete e) st = evalIntExp e st
evalTipo (Percha e) st = evalIntExp e st
evalTipo (Cadena e) st = evalIntExp e st
evalTipo (Sintetica e) st = evalIntExp e st
evalTipo (TipoExpr e) st = evalIntExp e st

-- Ejecuta un comando desde un estado inicial vacío.
eval :: Comm -> State
eval p = evalComm p initState []

-- Ejecuta un comando sobre un estado y un mapa de tipos.
evalComm :: Comm -> State -> TypeMap -> State
evalComm comm s typeMap = fst (evalCommWithTypeMap comm s typeMap)

-- Ejecuta un comando y devuelve el estado junto con el mapa de tipos actualizado.
evalCommWithTypeMap :: Comm -> State -> TypeMap -> (State, TypeMap)
evalCommWithTypeMap Skip s typeMap = (s, typeMap)
evalCommWithTypeMap Draw s typeMap = (s, typeMap)
evalCommWithTypeMap (Let var expInt) s typeMap = (update var (evalIntExp expInt s) s, typeMap)
evalCommWithTypeMap (Each vars tipo) s typeMap =
  let newState = evalEach vars tipo s
      newTypeMap = updateEachType vars tipo s typeMap
  in (newState, newTypeMap)
evalCommWithTypeMap (Seq Skip c1) s typeMap = evalCommWithTypeMap c1 s typeMap
evalCommWithTypeMap (Seq c0 c1) s typeMap =
  let (s1, typeMap1) = evalCommWithTypeMap c0 s typeMap
  in evalCommWithTypeMap c1 s1 typeMap1
evalCommWithTypeMap (Cond b c0 c1) s typeMap =
  if evalBoolExp b s then evalCommWithTypeMap c0 s typeMap else evalCommWithTypeMap c1 s typeMap
evalCommWithTypeMap (Repeat c b) s typeMap =
  let (s1, typeMap1) = evalCommWithTypeMap c s typeMap
  in if evalBoolExp b s1
       then (s1, typeMap1)
       else evalCommWithTypeMap (Repeat c b) s1 typeMap1
evalCommWithTypeMap (Connect g ramas) s typeMap =
  case findMissingConnectType typeMap (nub (g : collectConnectVariables ramas)) of
    Just var -> error ("La variable '" ++ var ++ "' se usa en el connect pero no se le asignó un tipo.")
    Nothing -> unsafePerformIO (writeFile "izaje.tex" (renderGraphWithTypeMap typeMap (Connect g ramas)) >> return (s, typeMap))

-- Asigna a cada variable del bloque each el valor correspondiente de su tipo.
evalEach :: [Variable] -> Tipo -> State -> State
evalEach [] _ s = s
evalEach (var:vars) tipo s = evalEach vars tipo (update var (evalTipo tipo s) s)

-- Actualiza el tipo de cada variable del each en el mapa de tipos.
updateEachType :: [Variable] -> Tipo -> State -> TypeMap -> TypeMap
updateEachType [] _ _ typeMap = typeMap
updateEachType (var:vars) tipo s typeMap =
  updateEachType vars tipo s (updateTypeMap var (resolveTipo s tipo) typeMap)

-- Evalúa una expresión entera usando el estado actual.
evalIntExp :: IntExp -> State -> Double
evalIntExp (Const valor) _ = valor
evalIntExp (Var variable) estado = lookfor variable estado
evalIntExp (UMinus expInt) estado = -(evalIntExp expInt estado)
evalIntExp (Plus exp1 exp2) estado = evalIntExp exp1 estado + evalIntExp exp2 estado
evalIntExp (Minus exp1 exp2) estado = evalIntExp exp1 estado - evalIntExp exp2 estado
evalIntExp (Times exp1 exp2) estado = evalIntExp exp1 estado * evalIntExp exp2 estado
evalIntExp (Div exp1 exp2) estado = evalIntExp exp1 estado / evalIntExp exp2 estado

-- Evalúa una expresión booleana según el estado actual.
evalBoolExp :: BoolExp -> State -> Bool
evalBoolExp BTrue _ = True
evalBoolExp BFalse _ = False
evalBoolExp (Eq exp1 exp2) estado = evalIntExp exp1 estado == evalIntExp exp2 estado
evalBoolExp (Lt exp1 exp2) estado = evalIntExp exp1 estado < evalIntExp exp2 estado
evalBoolExp (Gt exp1 exp2) estado = evalIntExp exp1 estado > evalIntExp exp2 estado
evalBoolExp (And exp1 exp2) estado = evalBoolExp exp1 estado && evalBoolExp exp2 estado
evalBoolExp (Or exp1 exp2) estado = evalBoolExp exp1 estado || evalBoolExp exp2 estado
evalBoolExp (Not exp1) estado = not (evalBoolExp exp1 estado)

-- Genera el texto LaTeX para dibujar el grafo del programa.
renderGraph :: Comm -> String
renderGraph = renderGraphWithTypeMap []

-- Genera el texto LaTeX para dibujar el grafo con etiquetas de tipo.
renderGraphWithTypeMap :: TypeMap -> Comm -> String
renderGraphWithTypeMap typeMap (Connect g ramas) =
  let rawEdges = collectEdges g ramas ++ collectSameLevelPerchaEdges typeMap ramas
      edges = map (relabelEdgeLabel typeMap) rawEdges
      nodes = nub (g : concatMap nodeVarsFromRama ramas)
      positions = treeLayout nodes g ramas
      nodeLines = concatMap (renderVertex typeMap) positions
      edgeLines = map renderEdge edges
  in unlines (["\\documentclass[a4paper,12pt]{article}",
              "",
              "% Codificación y fuentes",
              "\\usepackage[utf8]{inputenc}",
              "\\usepackage[T1]{fontenc}",
              "",
              "% Gráficos",
              "\\usepackage{tikz}",
              "\\usepackage{tkz-graph}",
              "",
              "\\begin{document}",
              "",
              "\\begin{tikzpicture}",
              "    \\GraphInit[vstyle=Normal]",
              "    \\SetGraphUnit{4}"]
             ++ nodeLines
             ++ edgeLines
             ++ ["\\end{tikzpicture}",
                 "",
                 "\\end{document}"])
renderGraphWithTypeMap _ _ = unlines ["\\documentclass[a4paper,12pt]{article}",
                                    "\\usepackage[utf8]{inputenc}",
                                    "\\usepackage[T1]{fontenc}",
                                    "\\usepackage{tikz}",
                                    "\\usepackage{tkz-graph}",
                                    "\\begin{document}",
                                    "\\begin{tikzpicture}",
                                    "\\GraphInit[vstyle=Normal]",
                                    "\\SetGraphUnit{4}",
                                    "\\end{tikzpicture}",
                                    "\\end{document}"]

-- Arma la línea TikZ para dibujar un vértice con su etiqueta, si corresponde.
renderVertex :: TypeMap -> (Variable, (Double, Double)) -> [String]
renderVertex typeMap (v, (x, y)) =
  let baseVertex = "    \\Vertex[style={scale=0.7},x=" ++ formatCoord x ++ ",y=" ++ formatCoord y ++ "]{" ++ v ++ "}"
      valueLabel = nodeValueLabel typeMap v
  in if null valueLabel
       then [baseVertex]
       else [baseVertex,
             "    \\node[font=\\scriptsize, align=center] at (" ++ formatCoord x ++ "," ++ formatCoord (y - 0.45) ++ ") {" ++ valueLabel ++ "};"]

-- Devuelve la etiqueta numérica que se muestra junto a un nodo.
nodeValueLabel :: TypeMap -> Variable -> String
nodeValueLabel typeMap var =
  case lookupType var typeMap of
    Just (Gancho e) -> formatValueInTypeMap typeMap e ++ " tn"
    Just (Grillete e) -> formatValueInTypeMap typeMap e ++ " tn"
    Just (Percha e) -> formatValueInTypeMap typeMap e ++ " tn"
    Just (Cadena e) -> formatValueInTypeMap typeMap e ++ " tn"
    Just (Sintetica e) -> formatValueInTypeMap typeMap e ++ " tn"
    Just (TipoExpr e) -> formatValueInTypeMap typeMap e ++ " tn"
    _ -> ""

-- Reemplaza la etiqueta de una arista con el valor del tipo correspondiente.
relabelEdgeLabel :: TypeMap -> (Variable, Variable, Maybe Variable) -> (Variable, Variable, Maybe String)
relabelEdgeLabel typeMap (a, b, label) =
  case label of
    Nothing -> (a, b, Nothing)
    Just var -> (a, b, Just (edgeLabel typeMap var))

-- Obtiene la etiqueta legible de una conexión según su tipo.
edgeLabel :: TypeMap -> Variable -> String
edgeLabel typeMap var =
  case lookupType var typeMap of
    Just (Gancho e) -> "gancho " ++ formatValueInTypeMap typeMap e ++ "tn"
    Just (Grillete e) -> "grillete " ++ formatValueInTypeMap typeMap e ++ "tn"
    Just (Percha e) -> "percha " ++ formatValueInTypeMap typeMap e ++ "tn"
    Just (Cadena e) -> "cad " ++ formatValueInTypeMap typeMap e ++ "tn"
    Just (Sintetica e) -> "sint " ++ formatValueInTypeMap typeMap e ++ "tn"
    Just (TipoExpr e) -> "carga " ++ formatValueInTypeMap typeMap e ++ "tn"
    _ -> var

-- Formatea el valor de una expresión numérica usando el mapa de tipos si es necesario.
formatValueInTypeMap :: TypeMap -> DoubleExp -> String
formatValueInTypeMap typeMap (Const value) = formatCoord value
formatValueInTypeMap typeMap (Var variable) =
  case lookupType variable typeMap of
    Just (TipoExpr e) -> formatValueInTypeMap typeMap e
    Just (Gancho e) -> formatValueInTypeMap typeMap e
    Just (Grillete e) -> formatValueInTypeMap typeMap e
    Just (Percha e) -> formatValueInTypeMap typeMap e
    Just (Cadena e) -> formatValueInTypeMap typeMap e
    Just (Sintetica e) -> formatValueInTypeMap typeMap e
    _ -> "0"
formatValueInTypeMap typeMap (UMinus e) = "-" ++ formatValueInTypeMap typeMap e
formatValueInTypeMap typeMap (Plus e1 e2) = formatValueInTypeMap typeMap e1 ++ "+" ++ formatValueInTypeMap typeMap e2
formatValueInTypeMap typeMap (Minus e1 e2) = formatValueInTypeMap typeMap e1 ++ "-" ++ formatValueInTypeMap typeMap e2
formatValueInTypeMap typeMap (Times e1 e2) = formatValueInTypeMap typeMap e1 ++ "*" ++ formatValueInTypeMap typeMap e2
formatValueInTypeMap typeMap (Div e1 e2) = formatValueInTypeMap typeMap e1 ++ "/" ++ formatValueInTypeMap typeMap e2
--formatValueInTypeMap _ _ = "0"

-- Formatea una expresión numérica sin utilizar un mapa de tipos.
formatValue :: DoubleExp -> String
formatValue e = formatValueInTypeMap [] e

-- Formatea un número para que pueda insertarse sin problemas en TikZ.
formatCoord :: Double -> String
formatCoord value =
  let rounded = round value :: Int
  in if fromIntegral rounded == value then show rounded else show value

-- Reúne todas las aristas del grafo raíz con sus ramas.
collectEdges :: Variable -> [Rama] -> [(Variable, Variable, Maybe Variable)]
collectEdges raiz ramas = nub (concatMap (collectEdgesFrom raiz) ramas)

-- Agrega aristas horizontales entre perchas del mismo nivel.
collectSameLevelPerchaEdges :: TypeMap -> [Rama] -> [(Variable, Variable, Maybe Variable)]
collectSameLevelPerchaEdges typeMap ramas = collectPerchaLevels (perchaLevelsFrom typeMap ramas)

collectPerchaLevels :: [[Variable]] -> [(Variable, Variable, Maybe Variable)]
collectPerchaLevels [] = []
collectPerchaLevels (nivel:niveles) = connectPerchas nivel ++ collectPerchaLevels niveles

connectPerchas :: [Variable] -> [(Variable, Variable, Maybe Variable)]
connectPerchas [] = []
connectPerchas [_] = []
connectPerchas (a:b:rest) = (a, b, Nothing) : connectPerchas (b:rest)

-- Extrae las aristas de una rama específica.
collectEdgesFrom :: Variable -> Rama -> [(Variable, Variable, Maybe Variable)]
collectEdgesFrom parent (R (En e) p rs) = (parent, p, Just e) : concatMap (collectEdgesFrom p) rs
collectEdgesFrom parent (R SinEslinga p rs) = concatMap (collectEdgesFrom p) rs
collectEdgesFrom parent (Rc a b) = [(parent, b, Just a)]

-- Obtiene todos los nodos que aparecen en una rama.
nodeVarsFromRama :: Rama -> [Variable]
nodeVarsFromRama (R _ p rs) = p : concatMap nodeVarsFromRama rs
nodeVarsFromRama (Rc _ b) = [b]

-- Organiza los nodos por niveles del árbol.
nodeLevelsFrom :: [Rama] -> [[Variable]]
nodeLevelsFrom branches =
  let first = directNodes branches
      rest = collectLevelChildren branches
  in first : rest

-- Organiza los nodos de percha por niveles para dibujar conexiones laterales.
perchaLevelsFrom :: TypeMap -> [Rama] -> [[Variable]]
perchaLevelsFrom typeMap branches =
  let first = directPerchaNodes typeMap branches
      rest = collectPerchaLevelChildren typeMap branches
  in first : rest

-- Obtiene los nodos hijos de cada nivel.
collectLevelChildren :: [Rama] -> [[Variable]]
collectLevelChildren [] = []
collectLevelChildren branches =
  let children = concatMap childBranches branches
  in if null children then [] else directNodes children : collectLevelChildren children

-- Obtiene los nodos hijos de percha de cada nivel.
collectPerchaLevelChildren :: TypeMap -> [Rama] -> [[Variable]]
collectPerchaLevelChildren typeMap [] = []
collectPerchaLevelChildren typeMap branches =
  let children = concatMap perchaChildBranches branches
  in if null children then [] else directPerchaNodes typeMap children : collectPerchaLevelChildren typeMap children

-- Devuelve las ramas hijas de una rama.
childBranches :: Rama -> [Rama]
childBranches (R _ _ rs) = rs
childBranches (Rc _ _) = []

-- Devuelve las ramas hijas que participan en niveles de percha.
perchaChildBranches :: Rama -> [Rama]
perchaChildBranches (R _ _ rs) = rs
perchaChildBranches (Rc _ _) = []

-- Obtiene los nodos directos de un conjunto de ramas.
directNodes :: [Rama] -> [Variable]
directNodes [] = []
directNodes (R _ p _:rs) = p : directNodes rs
directNodes (Rc _ b:rs) = b : directNodes rs

-- Obtiene los nodos percha directos de un conjunto de ramas.
directPerchaNodes :: TypeMap -> [Rama] -> [Variable]
directPerchaNodes typeMap [] = []
directPerchaNodes typeMap (R _ p _:rs) =
  if isPerchaVar typeMap p then p : directPerchaNodes typeMap rs else directPerchaNodes typeMap rs
directPerchaNodes typeMap (Rc _ _:rs) = directPerchaNodes typeMap rs

-- Filtra solo las perchas de una lista de nodos.
filterPerchaNodes :: TypeMap -> [Variable] -> [Variable]
filterPerchaNodes typeMap = filter (\v -> case lookupType v typeMap of Just (Percha _) -> True; _ -> False)

-- Determina si una variable es de tipo percha.
isPerchaVar :: TypeMap -> Variable -> Bool
isPerchaVar typeMap v = case lookupType v typeMap of
  Just (Percha _) -> True
  _ -> False

-- Calcula las posiciones de los nodos para dibujar el árbol en 2D.
treeLayout :: [Variable] -> Variable -> [Rama] -> [(Variable, (Double, Double))]
treeLayout _ root ramas =
  let rootPos = (root, (0, 3))
      leafPositions = leafXByVar ramas
      childPositions = layoutChildren leafPositions 2.0 ramas
  in dedupePositions (rootPos : childPositions)

-- Devuelve las hojas de una estructura de ramas de izquierda a derecha.
leftToRightLeaves :: [Rama] -> [Variable]
leftToRightLeaves = concatMap branchLeaves

-- Extrae las hojas de una rama.
branchLeaves :: Rama -> [Variable]
branchLeaves (R _ _ rs) = concatMap branchLeaves rs
branchLeaves (Rc _ b) = [b]

-- Asigna una posición horizontal a cada hoja para distribuir el árbol.
leafXByVar :: [Rama] -> [(Variable, Double)]
leafXByVar ramas =
  let leaves = leftToRightLeaves ramas
      totalLeaves = length leaves
      spacing = if totalLeaves <= 1 then 0 else 3.0
      offsets = [fromIntegral i * spacing - ((fromIntegral (totalLeaves - 1)) / 2) * spacing | i <- [0 .. totalLeaves - 1]]
  in zip leaves offsets

-- Obtiene el nombre del nodo asociado a una rama.
branchVariable :: Rama -> Variable
branchVariable (R _ p _) = p
branchVariable (Rc _ b) = b

-- Devuelve las ramas hijas de una rama.
branchChildren :: Rama -> [Rama]
branchChildren (R _ _ rs) = rs
branchChildren (Rc _ _) = []

-- Obtiene el vínculo entre hojas y su posición en el subárbol.
subtreeLeafBindings :: [(Variable, Double)] -> Rama -> [(Variable, Double)]
subtreeLeafBindings leafPositions (Rc _ b) =
  case lookup b leafPositions of
    Just x  -> [(b, x)]
    Nothing -> []
subtreeLeafBindings leafPositions (R _ _ rs) = concatMap (subtreeLeafBindings leafPositions) rs

-- Calcula la coordenada x central de una rama a partir de sus hojas.
nodeCenterX :: [(Variable, Double)] -> Rama -> Double
nodeCenterX leafPositions rama =
  let xs = map snd (subtreeLeafBindings leafPositions rama)
  in if null xs then 0 else sum xs / fromIntegral (length xs)

-- Posiciona los hijos de una rama en el layout del árbol.
layoutChildren :: [(Variable, Double)] -> Double -> [Rama] -> [(Variable, (Double, Double))]
layoutChildren _ _ [] = []
layoutChildren leafPositions baseY ramas = concatMap (layoutBranch leafPositions baseY) ramas

-- Calcula la posición de una rama y sus descendientes.
layoutBranch :: [(Variable, Double)] -> Double -> Rama -> [(Variable, (Double, Double))]
layoutBranch leafPositions y rama =
  let nodeX = nodeCenterX leafPositions rama
      current = (branchVariable rama, (nodeX, y))
      descendants = concatMap (layoutBranch leafPositions (y - 2.0)) (branchChildren rama)
  in current : descendants

-- Genera la línea TikZ para dibujar una arista.
renderEdge :: (Variable, Variable, Maybe String) -> String
renderEdge (a, b, Nothing) = "    \\draw (" ++ a ++ ") -- (" ++ b ++ ");"
renderEdge (a, b, Just label) = "    \\draw (" ++ a ++ ") -- node[midway, sloped, above, font=\\scriptsize]{" ++ label ++ "} (" ++ b ++ ");"

-- Elimina posiciones duplicadas al dibujar el grafo.
dedupePositions :: [(Variable, (Double, Double))] -> [(Variable, (Double, Double))]
dedupePositions [] = []
dedupePositions (p:ps) =
  addUniquePosition p (dedupePositions ps)

-- Agrega una posición solo si esa variable no apareció antes.
addUniquePosition :: (Variable, (Double, Double)) -> [(Variable, (Double, Double))] -> [(Variable, (Double, Double))]
addUniquePosition p [] = [p]
addUniquePosition (v, pos) xs =
  if any (\(x, _) -> x == v) xs
    then xs
    else (v, pos) : xs

-- Verifica que todas las variables usadas en una expresión numérica estén declaradas.
validateDoubleExp :: [String] -> DoubleExp -> Either String ()
validateDoubleExp declNames (Var variable) = validateVariable declNames variable
validateDoubleExp declNames (UMinus e) = validateDoubleExp declNames e
validateDoubleExp declNames (Plus e1 e2) = do validateDoubleExp declNames e1
                                              validateDoubleExp declNames e2
validateDoubleExp declNames (Minus e1 e2) = do validateDoubleExp declNames e1
                                               validateDoubleExp declNames e2
validateDoubleExp declNames (Times e1 e2) = do validateDoubleExp declNames e1
                                               validateDoubleExp declNames e2
validateDoubleExp declNames (Div e1 e2) = do validateDoubleExp declNames e1
                                             validateDoubleExp declNames e2
validateDoubleExp _ _ = Right ()

-- Verifica que todas las variables usadas en una expresión booleana estén declaradas.
validateBoolExp :: [String] -> BoolExp -> Either String ()
validateBoolExp declNames (Eq e1 e2) = do validateDoubleExp declNames e1
                                          validateDoubleExp declNames e2
validateBoolExp declNames (Lt e1 e2) = do validateDoubleExp declNames e1
                                          validateDoubleExp declNames e2
validateBoolExp declNames (Gt e1 e2) = do validateDoubleExp declNames e1
                                          validateDoubleExp declNames e2
validateBoolExp declNames (And b1 b2) = do validateBoolExp declNames b1
                                           validateBoolExp declNames b2
validateBoolExp declNames (Or b1 b2) = do validateBoolExp declNames b1
                                          validateBoolExp declNames b2
validateBoolExp declNames (Not b) = validateBoolExp declNames b
validateBoolExp _ _ = Right ()

-- Comprueba que no haya mezclas incompatibles de perchas y otros conectores por nivel.
validatePerchaLevelConsistency :: TypeMap -> [Rama] -> Either String ()
validatePerchaLevelConsistency typeMap ramas = checkLevels (nodeLevelsFrom ramas)
  where
    checkLevels [] = Right ()
    checkLevels (level:levels) =
      if null level
        then checkLevels levels
        else do
          validateLevelWithPercha typeMap level
          checkLevels levels

validateLevelWithPercha :: TypeMap -> [Variable] -> Either String ()
validateLevelWithPercha typeMap vars =
  let uniqVars = nub vars
      perchaNodes = filterPerchaNodes typeMap uniqVars
      mixedConnectorNodes = filter (\v -> isGanchoOrGrilleteType v typeMap) uniqVars
  in if not (null perchaNodes) && not (null mixedConnectorNodes)
       then Left "En un nivel donde hay conectores de tipo percha, no puede haber conectores de otro tipo."
       else Right ()
