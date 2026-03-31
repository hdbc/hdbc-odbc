{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Database.HDBC.ODBC.Log
  ( hdbcLog
  , hdbcTrace
  ) where

import System.IO

hdbcLog :: String -> IO ()
#ifdef DEBUG_PRINT
hdbcLog m = hPutStrLn stderr ("\n" ++ m)
#else
hdbcLog _ = return ()
#endif

hdbcTrace :: String -> IO ()
#ifdef TRACE_PRINT
hdbcTrace m = hPutStrLn stderr ("\n" ++ m)
#else
hdbcTrace _ = return ()
#endif
