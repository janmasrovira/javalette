resolver=lts-8.0
package-flags=--package temporary --package process --package filepath --package directory
rootDir=..
srcDir=$(rootDir)/src
jvlDir=Javalette
gramDir=$(jvlDir)/Grammar
jlc=javalette
hsFiles=$(shell find $(srcDir) -type f -name '*.hs')

$(rootDir)/$(jlc): $(gramDir)/ParJavalette.hs $(gramDir)/LexJavalette.hs $(hsFiles) $(rootDir)/javalette.cabal
	stack install --local-bin-path=$(rootdir)

$(gramDir)/ParJavalette.y $(gramDir)/LexJavalette.x: $(jvlDir)/Javalette.cf
	bnfc --haskell --ghc $(jvlDir)/Javalette.cf -p Javalette.Grammar -o $(srcDir)
	rm $(gramDir)/SkelJavalette.hs $(gramDir)/TestJavalette.hs $(gramDir)/DocJavalette.txt

$(gramDir)/ParJavalette.hs: $(gramDir)/ParJavalette.y
	happy -gca $(input)

$(gramDir)/LexJavalette.hs: $(gramDir)/LexJavalette.x
	alex -g $(input)

.PHONY: test
test: $(rootDir)/$(jlc)
	echo "testing"
	cd $(rootDir) && cd tester &&	stack exec runhaskell --resolver=$(resolver) $(package-flags) -- Grade.hs $(rootDir) -s $(jlc)
	rm -rf $(rootDir)/graderTestSuite
