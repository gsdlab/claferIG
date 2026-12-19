{-# LANGUAGE GeneralizedNewtypeDeriving #-}

{-
 Copyright (C) 2012-2017 Jimmy Liang <http://gsd.uwaterloo.ca>

 Permission is hereby granted, free of charge, to any person obtaining a copy of
 this software and associated documentation files (the "Software"), to deal in
 the Software without restriction, including without limitation the rights to
 use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies
 of the Software, and to permit persons to whom the Software is furnished to do
 so, subject to the following conditions:

 The above copyright notice and this permission notice shall be included in all
 copies or substantial portions of the Software.

 THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
 SOFTWARE.
-}

module Language.Clafer.IG.AlloyIGInterface where

import Control.Applicative
import Control.Monad
import Control.Monad.Catch
import Control.Monad.IO.Class
import Control.Monad.Reader
import Control.Monad.Trans.State.Strict
import Data.Map as Map hiding (null)
import Data.Maybe
import Language.Clafer.Front.AbsClafer (Span(..), Pos(..))
import Language.Clafer.IG.Process
import Prelude
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Info (arch, os)

-- | An interface to the Alloy Analyzer

-- | The process of alloyIG and the folder of its temporary files
newtype AlloyIGT m a = AlloyIGT (StateT (Maybe AlloyIGEnv) (ReaderT (Process, FilePath) m) a) deriving (Applicative, Functor, Monad, MonadIO, MonadThrow, MonadCatch, MonadMask)

instance MonadTrans AlloyIGT where
    lift = AlloyIGT . lift . lift

fetch :: Monad m => AlloyIGT m AlloyIGEnv
fetch = fromMaybe (error "AlloyIG not loaded.") `liftM` AlloyIGT get

fetches :: Monad m => (AlloyIGEnv -> a) -> AlloyIGT m a
fetches = (`liftM` fetch)

set :: Monad m => AlloyIGEnv -> AlloyIGT m ()
set = AlloyIGT . put . Just

proc :: Monad m => AlloyIGT m Process
proc = AlloyIGT $ asks fst

-- | The folder of the temporary files of the session, which alloyIG removes when it exits
sessionTmpdir :: Monad m => AlloyIGT m FilePath
sessionTmpdir = AlloyIGT $ asks snd

-- | Instance generator's environment
data AlloyIGEnv = AlloyIGEnv {alloyModel::String, sigMap::Map String Sig, scopes::Map String Integer, globalScope::Integer}


data Sig = Sig{s_name::String, s_multiplicity::Multiplicity, s_subset::Maybe String, s_startingScope::Maybe Integer}


data Multiplicity = One | Lone | Some | Any deriving (Eq, Read, Show)


newtype UnsatCore = UnsatCore{core::[Span]} deriving Show



withinRange :: Integer -> Multiplicity -> Bool
withinRange scope One = scope == 1
withinRange scope Lone = scope == 0 || scope == 1
withinRange scope Some = scope >= 1
withinRange _ Any = True


runAlloyIGT :: MonadIO m => AlloyIGT m a -> m a
runAlloyIGT run =
    do
        execPath <- liftIO $ executableDirectory
        -- Alloy's minisat prover and minisat built with optimization for this OS and CPU, each if it
        -- is installed next to claferIG in lib/<os>-<arch>/; otherwise Alloy uses its own builds,
        -- which are much slower. The prover gives the first solve and the unsat cores, and minisat
        -- the solves without them (next, check, fork and config).
        installed <- liftIO $ filterM (doesFileExist . snd) (solverLibraries execPath)
        let proverArg = ["-Dalloy.native.lib." ++ solver ++ "=" ++ library | (solver, library) <- installed]
        tmpdir <- liftIO newSessionTmpdir
        environment <- liftIO getEnvironment
        let tmpdirArgs = ["-Djava.io.tmpdir=" ++ tmpdir, "-Dclafer.ig.sessionTmpdir=true"]
        proce     <- liftIO $ pipeProcess "java" (["--enable-native-access=ALL-UNNAMED"] ++ proverArg ++ tmpdirArgs ++ ["-jar", execPath ++ "alloyIG.jar"])
                        (("TMPDIR", tmpdir) : Prelude.filter ((/= "TMPDIR") . fst) environment)

        runReaderT (evalStateT (unwrap run) Nothing) (proce, tmpdir)
    where
    unwrap (AlloyIGT a) = a


-- | The optimized minisat prover and minisat for this OS and CPU in lib/<os>-<arch>/ of the given
-- folder, where the clafer-tools bundles install them, each with the name of Alloy's system property
-- alloy.native.lib.<name>; none on a platform without them.
solverLibraries :: FilePath -> [(String, FilePath)]
solverLibraries dir = case (os, arch) of
    ("linux", "x86_64") -> both "linux-x86_64" "lib" ".so"
    ("linux", "aarch64") -> both "linux-aarch64" "lib" ".so"
    ("darwin", "aarch64") -> both "macos-arm64" "lib" ".dylib"
    ("darwin", "x86_64") -> both "macos-x86_64" "lib" ".dylib"
    ("mingw32", "x86_64") -> both "windows-x86_64" "" ".dll"
    ("mingw32", "aarch64") -> both "windows-arm64" "" ".dll"
    _ -> []
    where
    both platform prefix extension =
        [(solver, dir </> "lib" </> platform </> (prefix ++ solver ++ extension)) | solver <- ["minisatprover", "minisat"]]


-- | A new folder for the temporary files of Alloy, which alloyIG removes when it exits.
newSessionTmpdir :: IO FilePath
newSessionTmpdir =
    do
        tmp <- getTemporaryDirectory
        (name, handle) <- openTempFile tmp "claferIG"
        hClose handle
        let tmpdir = name ++ ".d"
        createDirectory tmpdir
        removeFile name
        return tmpdir


getAlloyModel :: MonadIO m => AlloyIGT m String
getAlloyModel = fetches alloyModel


getSigs :: MonadIO m => AlloyIGT m [String]
getSigs = keys `liftM` fetches sigMap

-- | Call load before any other commands.
load :: Process -> String -> IO AlloyIGEnv
load proce alloyModel' =
    do
        putMessage proce "load"
        putMessage proce alloyModel'
        numberOfSigs <- readMessage proce
        sigs <- replicateM numberOfSigs readSig

        let sigMap' = fromList [(s_name sig, sig) | sig <- sigs]
        let scopes' = Map.empty
        globalScope' <- readMessage proce

        return $ AlloyIGEnv alloyModel' sigMap' scopes' globalScope'
    where
    readSig =
        do
            sig <- getMessage proce
            multiplicity <- readMessage proce
            subset <- getMessage proce
            hasStartingScope <- readMessage proce
            startingScope <-
                if hasStartingScope then Just <$> readMessage proce else return Nothing
            return $ Sig sig multiplicity (if null subset then Nothing else Just subset) startingScope


sendLoadCommand :: MonadIO m => String -> AlloyIGT m ()
sendLoadCommand alloyModel' =
    do
        proc' <- proc
        env <- liftIO $ load proc' alloyModel'
        set env

        sigs <- elems `liftM` fetches sigMap
        mapM_ resetScope sigs
    where
    resetScope Sig{s_name = name, s_startingScope = startingScope} =
        void $ sendSetScopeCommand name $ fromMaybe 1 startingScope


-- | Get the next solution from alloyIG
sendNextCommand :: MonadIO m => AlloyIGT m (Maybe String)
sendNextCommand =
    do
        putMsg "next"
        status <- readMsg
        case status of
            True  -> Just `liftM` getMsg
            False -> return Nothing


-- | Check an assertion in alloyIG: its counterexample, if any
sendCheckCommand :: MonadIO m => String -> AlloyIGT m (Maybe String)
sendCheckCommand assertion =
    do
        putMsg "check"
        putMsg assertion
        status <- readMsg
        case status of
            True  -> Just `liftM` getMsg
            False -> return Nothing


getScope :: MonadIO m => String -> AlloyIGT m Integer
getScope sig =
    do
        rscopes <- fetches scopes
        maybe getGlobalScope return $ Map.lookup sig rscopes


getScopes :: MonadIO m => AlloyIGT m [(String, Integer)]
getScopes = toList `liftM` fetches scopes


-- | Tell alloyIG to change the scope of a sig
sendSetScopeCommand :: MonadIO m => String -> Integer -> AlloyIGT m (Maybe String)
sendSetScopeCommand sig scope =
    do
        sigMap' <- fetches sigMap
        let Sig{s_multiplicity = multiplicity, s_subset = subset} = sigMap' ! sig

        -- Alloy has a fit when trying to set a scope outside its multiplicity
        -- Don't send command if outside its multiplicity but continue the illusion that
        -- the scope was set
        case subset of
            Nothing ->
                do
                    when (withinRange scope multiplicity) $
                        do
                            putMsg "setScope"
                            putMsg sig
                            putMsg $ show scope
                    rscopes <- fetches scopes
                    env <- fetch
                    set env {scopes = Map.insert sig scope rscopes}
                    return $ Nothing
            Just sub ->
                return $ Just sub


getGlobalScope :: MonadIO m => AlloyIGT m Integer
getGlobalScope = fetches globalScope


-- | Tell alloyIG to change the global scope
sendSetGlobalScopeCommand :: MonadIO m => Integer -> AlloyIGT m ()
sendSetGlobalScopeCommand scope =
    do
        putMsg "setGlobalScope"
        putMsg $ show scope

        env <- fetch
        set env {globalScope = scope}


-- | Tell alloyIG to recalculate the solution
sendResolveCommand :: MonadIO m => AlloyIGT m ()
sendResolveCommand = putMsg "resolve"


-- | Tell alloyIG to save the current state
sendSaveStateCommand :: MonadIO m => AlloyIGT m ()
sendSaveStateCommand = putMsg "saveState"


-- | Tell alloyIG to restore the state
sendRestoreStateCommand :: MonadIO m => AlloyIGT m ()
sendRestoreStateCommand = putMsg "restoreState"


-- | Tell alloyIG to remove the constraint
sendRemoveConstraintCommand :: MonadIO m => Span -> AlloyIGT m ()
sendRemoveConstraintCommand s = case s of
    (Span from to) ->
        do
            putMsg "removeConstraint"
            sendPosition from >> sendPosition to
    where
    sendPosition (Pos line column) =
        putMsg (show line) >> putMsg (show column)

-- | Tell alloyIG to return the unsat core of the previous operation
sendUnsatCoreCommand :: MonadIO m => AlloyIGT m UnsatCore
sendUnsatCoreCommand =
    do
        putMsg "unsatCore"
        coreLength <- readMsg
        core'       <- replicateM coreLength readConstraint
        return $ UnsatCore core'
    where
    readPosition   = liftM2 Pos readMsg readMsg
    readConstraint = liftM2 Span readPosition readPosition


-- | Tell alloyIG to change the unsat core minimization level.
--  0 -> Fastest,
--  1 -> Medium,
--  2 -> Best
sendSetUnsatCoreMinimizationCommand :: MonadIO m => Integer -> AlloyIGT m ()
sendSetUnsatCoreMinimizationCommand level =
    do
        putMsg "unsatCoreMinimization"
        putMsg $ show level


-- | Tell alloyIG to change the bitwidth
sendSetBitwidthCommand :: MonadIO m => Integer -> AlloyIGT m ()
sendSetBitwidthCommand bitwidth =
    do
        when (bitwidth < 0) $ error (show bitwidth ++ " is not a valid bitwidth.")
        putMsg "setBitwidth"
        putMsg $ show bitwidth


-- | Get a trace of a dynamic model with the same states as the trace given last before the given
--   state, which differs from the traces given so far
sendForkCommand :: MonadIO m => Integer -> AlloyIGT m (Maybe String)
sendForkCommand state =
    do
        putMsg "fork"
        putMsg $ show state
        status <- readMsg
        case status of
            True  -> Just `liftM` getMsg
            False -> return Nothing


-- | Get a trace of a dynamic model whose relations that do not change over time differ from those
--   of the traces given so far
sendNextConfigurationCommand :: MonadIO m => AlloyIGT m (Maybe String)
sendNextConfigurationCommand =
    do
        putMsg "nextConfiguration"
        status <- readMsg
        case status of
            True  -> Just `liftM` getMsg
            False -> return Nothing


-- | Tell alloyIG to change the maximum length of the traces of a dynamic model
sendSetMaxTraceLengthCommand :: MonadIO m => Integer -> AlloyIGT m ()
sendSetMaxTraceLengthCommand traceLength =
    do
        when (traceLength < 1) $ error (show traceLength ++ " is not a valid trace length.")
        putMsg "setMaxTraceLength"
        putMsg $ show traceLength


-- | Tell alloyIG to quit
sendQuitCommand :: MonadIO m => AlloyIGT m ()
sendQuitCommand = putMsg "quit"


getMsg :: MonadIO m => AlloyIGT m String
getMsg = getMessage =<< proc

readMsg :: (MonadIO m, Read r) => AlloyIGT m r
readMsg = read `liftM` getMsg

putMsg :: MonadIO m => String -> AlloyIGT m ()
putMsg msg =
    do
        proc' <- proc
        putMessage proc' msg
