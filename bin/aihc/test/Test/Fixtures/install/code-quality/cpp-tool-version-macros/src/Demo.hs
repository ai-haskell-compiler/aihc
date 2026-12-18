module Demo where

#if !MIN_TOOL_VERSION_alex(3,2,0)
#error MIN_TOOL_VERSION_alex is missing
#endif

#if !MIN_TOOL_VERSION_ghc(9,0,0)
#error MIN_TOOL_VERSION_ghc is missing
#endif

data Token = Token
