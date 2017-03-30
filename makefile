# run with makepp

resolver=lts-8.0
package-flags=--package temporary --package process --package filepath --package directory
javlDir=src/Javalette
gramDir=$(javlDir)/Grammar
jlc=javalette

$(jlc): $(gramDir)/ParJavalette.hs $(gramDir)/LexJavalette.hs src/**/*.hs javalette.cabal app/Main.hs
	stack install --local-bin-path='.'

$(gramDir)/ParJavalette.y $(gramDir)/LexJavalette.x:
	bnfc --haskell --ghc $(javlDir)/Javalette.cf -p Javalette.Grammar -o src
	rm $(gramDir)/SkelJavalette.hs $(gramDir)/TestJavalette.hs $(gramDir)/DocJavalette.txt

$(gramDir)/ParJavalette.hs: $(gramDir)/ParJavalette.y
	happy -gca $(input)

$(gramDir)/LexJavalette.hs: $(gramDir)/LexJavalette.x
	alex -g $(input)

$(phony test): $(jlc)
	echo "testing"
	cd tester &&	stack exec runhaskell --resolver=$(resolver) $(package-flags) -- Grade.hs ../ -s $(jlc)
	rm -rf graderTestSuite
