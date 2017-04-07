package-flags=--package temporary --package process --package filepath --package directory
rootDir=.
projRootDir=..
srcDir=$(rootDir)/src
jvlDir=$(srcDir)/Javalette
gramDir=$(jvlDir)/Grammar
jlcName=javalette
jlc=$(projRootDir)/$(jlcName)
hsFiles=$(shell find $(srcDir) -type f -name '*.hs')
resolver=lts-8.8 # used for target 'test'

$(jlc): $(gramDir)/ParJavalette.hs $(gramDir)/LexJavalette.hs $(hsFiles) $(rootDir)/javalette.cabal
	stack install --local-bin-path=$(projRootDir)

$(gramDir)/ParJavalette.y $(gramDir)/LexJavalette.x: $(jvlDir)/Javalette.cf
	bnfc --haskell --ghc $(jvlDir)/Javalette.cf -p Javalette.Grammar -o $(srcDir)
	rm $(gramDir)/SkelJavalette.hs $(gramDir)/TestJavalette.hs $(gramDir)/DocJavalette.txt

$(gramDir)/ParJavalette.hs: $(gramDir)/ParJavalette.y
	happy -gca $<

$(gramDir)/LexJavalette.hs: $(gramDir)/LexJavalette.x
	alex -g $<

.PHONY: test
test: $(jlc)
	echo "testing"
	cd $(projRootDir) && cd tester &&	stack exec runhaskell --resolver=$(resolver) $(package-flags) -- Grade.hs $(projRootDir) -s $(jlcName)

.PHONY: clean
clean:
	rm -rf $(jlc) $(gramDir) $(projRootDir)/graderTestSuite

.PHONY: pack
pack: clean
	echo "packing"
