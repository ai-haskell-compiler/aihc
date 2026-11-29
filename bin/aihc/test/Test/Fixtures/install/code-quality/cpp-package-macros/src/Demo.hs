module Demo where

#if !defined(CURRENT_PACKAGE_KEY) || !defined(CURRENT_COMPONENT_ID) || !defined(CURRENT_PACKAGE_VERSION)
#error the package macros of cabal_macros.h are missing
#endif

data Token = Token
