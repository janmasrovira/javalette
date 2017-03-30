# run with makepp

javlDir=src/Javalette
gramDir=$(javlDir)/Grammar

javalette: $(gramDir)/ParJavalette.hs $(gramDir)/LexJavalette.hs src/**/*.hs javalette.cabal
	stack install --local-bin-path='.'

$(gramDir)/ParJavalette.y $(gramDir)/LexJavalette.x:
	bnfc --haskell --ghc $(javlDir)/Javalette.cf -p Javalette.Grammar -o src
	rm $(gramDir)/SkelJavalette.hs $(gramDir)/TestJavalette.hs $(gramDir)/DocJavalette.txt

$(gramDir)/ParJavalette.hs: $(gramDir)/ParJavalette.y
	happy -gca $(input)

$(gramDir)/LexJavalette.hs: $(gramDir)/LexJavalette.x
	alex -g $(input)
