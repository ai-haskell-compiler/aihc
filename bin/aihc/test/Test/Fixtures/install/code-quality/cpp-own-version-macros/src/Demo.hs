module Demo where

#if !defined(VERSION_demo_pkg)
#error VERSION_demo_pkg is missing
#endif

#if !MIN_VERSION_demo_pkg(0,1,0) || MIN_VERSION_demo_pkg(0,1,1)
#error MIN_VERSION_demo_pkg does not give the version of the package
#endif

data Token = Token
