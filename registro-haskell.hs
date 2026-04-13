import System.IO
import System.Directory (doesFileExist)
import Data.Time
import Data.List
import Data.Maybe
import Text.Read (readMaybe)
import Text.Printf (printf)

type Estudiante = (String, String, Bool, NominalDiffTime, Maybe UTCTime)

archivo :: FilePath
archivo = "University.txt"

cargarEstudiantes :: IO [Estudiante]
cargarEstudiantes = do
    existe <- doesFileExist archivo
    if not existe
        then return []
        else do
            contenido <- readFile archivo
            length contenido `seq` return ()   
            return $ mapMaybe parseLineaSegura (filter (not . null) (lines contenido))

parseLineaSegura :: String -> Maybe Estudiante
parseLineaSegura linea =
    case split ',' linea of
        [cod, nombre, estadoTxt, tiempoTxt, entradaTxt] -> do
            estado <- readMaybe estadoTxt :: Maybe Bool
            tiempo <- readMaybe tiempoTxt :: Maybe NominalDiffTime
            let entrada =
                    if null entradaTxt
                        then Just Nothing
                        else Just (readMaybe entradaTxt :: Maybe UTCTime)
            case entrada of
                Just ent -> Just (cod, nombre, estado, tiempo, ent)
                Nothing  -> Nothing
        _ -> Nothing

guardarEstudiantes :: [Estudiante] -> IO ()
guardarEstudiantes ests =
    writeFile archivo (unlines (map mostrar ests))

mostrar :: Estudiante -> String
mostrar (cod, nombre, estado, tiempo, entrada) =
    intercalate ","
        [ cod
        , nombre
        , show estado
        , show tiempo
        , maybe "" show entrada
        ]

split :: Char -> String -> [String]
split _ [] = [""]
split c s =
    let (l, s') = break (== c) s
    in case s' of
        []      -> [l]
        (_:s'') -> l : split c s''

buscar :: String -> [Estudiante] -> Maybe Estudiante
buscar cod = find (\(i, _, _, _, _) -> i == cod)

buscarDentro :: String -> [Estudiante] -> Maybe Estudiante
buscarDentro cod = find (\(i, _, estado, _, _) -> i == cod && estado)

actualizar :: Estudiante -> [Estudiante] -> [Estudiante]
actualizar est = map (\e@(i, _, _, _, _) -> if i == getId est then est else e)

getId :: Estudiante -> String
getId (i, _, _, _, _) = i

checkIn :: String -> [Estudiante] -> IO [Estudiante]
checkIn cod ests = do
    ahora <- getCurrentTime
    case buscar cod ests of
        Just (i, n, False, t, _) -> do
            let nuevo = (i, n, True, t, Just ahora)
            putStrLn "Entrada registrada."
            return (actualizar nuevo ests)

        Just (_, _, True, _, _) -> do
            putStrLn "El estudiante ya está dentro."
            return ests

        Nothing -> do
            putStrLn "Estudiante no encontrado."
            return ests

checkOut :: String -> [Estudiante] -> IO [Estudiante]
checkOut cod ests = do
    ahora <- getCurrentTime
    case buscar cod ests of
        Just (i, n, True, t, Just entrada) -> do
            let tiempoSesion = diffUTCTime ahora entrada
            let nuevo = (i, n, False, t + tiempoSesion, Nothing)
            putStrLn ("Salida registrada. Tiempo de esta sesión: " ++ formatearTiempo tiempoSesion)
            return (actualizar nuevo ests)

        Just (_, _, False, _, _) -> do
            putStrLn "El estudiante no está dentro de la universidad."
            return ests

        Just (_, _, True, _, Nothing) -> do
            putStrLn "Error: el estudiante figura dentro, pero no tiene hora de entrada."
            return ests

        Nothing -> do
            putStrLn "Estudiante no encontrado."
            return ests

formatearTiempo :: NominalDiffTime -> String
formatearTiempo t =
    let totalSeg = floor t :: Int
        (horas, r1) = totalSeg `divMod` 3600
        (mins, segs) = r1 `divMod` 60
    in printf "%02d:%02d:%02d" horas mins segs

mostrarTiempo :: Estudiante -> IO ()
mostrarTiempo (_, nombre, estado, tiempo, entrada) = do
    ahora <- getCurrentTime
    let total = case (estado, entrada) of
                    (True, Just e) -> tiempo + diffUTCTime ahora e
                    _              -> tiempo
    putStrLn (nombre ++ " ha estado " ++ formatearTiempo total ++ " en la universidad.")

menu :: [Estudiante] -> IO ()
menu ests = do
    putStrLn "\n--- MENU ---"
    putStrLn "1. Registrar entrada"
    putStrLn "2. Registrar salida"
    putStrLn "3. Buscar estudiante"
    putStrLn "4. Listar estudiantes"
    putStrLn "5. Salir"
    putStr "Opción: "
    hFlush stdout
    opcion <- getLine

    case opcion of
        "1" -> do
            putStr "ID: "
            hFlush stdout
            cod <- getLine
            nuevos <- checkIn cod ests
            guardarEstudiantes nuevos
            menu nuevos

        "2" -> do
            putStr "ID: "
            hFlush stdout
            cod <- getLine
            nuevos <- checkOut cod ests
            guardarEstudiantes nuevos
            menu nuevos

        "3" -> do
            putStr "ID: "
            hFlush stdout
            cod <- getLine
            case buscarDentro cod ests of
                Just e@(_, nombre, _, _, _) -> do
                    putStrLn ("Nombre: " ++ nombre)
                    putStrLn "Está en la universidad."
                    mostrarTiempo e
                Nothing ->
                    putStrLn "No encontrado o el estudiante ya registró salida."
            menu ests

        "4" -> do
            cargados <- cargarEstudiantes
            putStrLn "\nLista de estudiantes:"
            mapM_ (\(i, n, estado, _, _) ->
                putStrLn (i ++ " - " ++ n ++ if estado then " [Dentro]" else " [Fuera]")) cargados
            menu cargados

        "5" ->
            putStrLn "Saliendo..."

        _ -> do
            putStrLn "Opción inválida."
            menu ests

main :: IO ()
main = do
    ests <- cargarEstudiantes
    menu ests