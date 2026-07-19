
#Apparently, stack ghci doesn't care about ghc-options and will just add -Wall after
#my flags, so to disable warnings in interactive sessions you have to pass the flags
#to stack ghci explicitly with --ghci-options
ghci:
	stack ghci --ghci-options="-Wno-unused-imports -Wno-unused-top-binds -Wno-missing-export-lists -Wno-missing-signatures -Wno-missing-methods -Wno-compat-unqualified-imports -Wno-unused-matches -Wno-unused-local-binds -Wno-incomplete-patterns -Wno-incomplete-uni-patterns -Wno-type-defaults -Wno-x-partial"