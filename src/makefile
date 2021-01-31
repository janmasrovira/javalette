package-flags=--package temporary --package process --package filepath --package directory
makeDir=.
projRootDir=..
srcDir=$(makeDir)/javalettelib
libDir=$(projRootDir)/lib
docDir=$(projRootDir)/doc
jvlDir=$(srcDir)/Javalette
gramDir=$(jvlDir)/Grammar
jlisttest=$(makeDir)/jlisttest
testerDir=$(projRootDir)/tester
handinDir=$(projRootDir)/handin
handinContents=src doc lib
jlcName=jlc
jlc=$(projRootDir)/$(jlcName)
backend=-b LLVM
# llvm-as=llvm-as-3.8
# llc=llc-3.8
llvm-as=llvm-as
llc=llc
extensions=-x arrays1 -x arrays2 -x pointers -x objects1
hsFiles=$(shell find $(srcDir) -type f -name '*.hs')
resolver=lts-14.4 # used for target 'test'

all: $(jlc) $(libDir)/runtime.bc $(docDir)/javalette.pdf

.PHONY: setup
setup:
	stack install happy
	stack install alex
	stack install BNFC

$(jlc): $(gramDir)/ParJavalette.hs $(gramDir)/LexJavalette.hs $(hsFiles) $(makeDir)/javalette.cabal
	stack install --local-bin-path=$(projRootDir)

$(gramDir)/ParJavalette.y $(gramDir)/LexJavalette.x: $(jvlDir)/Javalette.cf
	bnfc --haskell --ghc $< -p Javalette.Grammar -o $(srcDir)
	rm $(gramDir)/SkelJavalette.hs $(gramDir)/TestJavalette.hs $(gramDir)/DocJavalette.txt

$(gramDir)/ParJavalette.hs: $(gramDir)/ParJavalette.y
	happy --info=happy-info.txt -gca $<

$(gramDir)/LexJavalette.hs: $(gramDir)/LexJavalette.x
	alex -g $<

$(libDir)/runtime.ll: $(libDir)/runtime.c
	clang -S -emit-llvm $< -o $@ -fPIE

$(libDir)/runtime.bc: $(libDir)/runtime.ll
	$(llvm-as) $< -o $@

$(docDir)/javalette.pdf: $(docDir)/javalette.org
	emacs $< --batch -f org-latex-export-to-pdf --kill

.PHONY: test
test: $(jlc) $(libDir)/runtime.bc
	cd $(testerDir) &&	stack exec runhaskell --resolver=$(resolver) $(package-flags) -- Grade.hs $(projRootDir) -s $(jlcName) $(backend) $(extensions)

.PHONY: test1
test1: $(jlc) $(libDir)/runtime.bc
	cd $(testerDir) &&	stack exec runhaskell --resolver=$(resolver) $(package-flags) -- Grade.hs $(projRootDir) -s $(jlcName)


.PHONY: clean
clean:
	rm -rf $(jlc) $(gramDir) $(projRootDir)/graderTestSuite $(handinDir) $(libDir)/runtime.bc $(libDir)/runtime.ll $(makeDir)/happy-info.txt

.PHONY: pack
pack:
	rm -rf $(handinDir) && mkdir -p $(handinDir)
	cd $(projRootDir) && tar --exclude-from=.tarignore -czf handin/partX-Y.tar.gz $(handinContents)
	cd $(testerDir) && stack exec runhaskell --resolver=$(resolver) $(package-flags) -- Grade.hs $(projRootDir)/handin -s $(jlcName) $(backend) $(extensions)
	cd $(handinDir) && rm -rf graderTestSuite $(jlcName) $(handinContents)

# Debug
.PHONY: run
run: $(jlc) $(libDir)/runtime.bc
	$(jlc) -d -x $(JVL).jl
	rm -f $(JVL).bc $(JVL).ln.bc $(JVL).o $(JVL).ln.o
	./$(JVL).x

.PHONY: llvm
llvm:
	clang -S -emit-llvm $(CC).cc -o $(CC).ll
	cat $(CC).ll

.PHONY: ass
ass:
	$(llvm-as) $(LL).ll -o $(LL).bc
	$(llc) $(Ll).bc -filetype=obj -o $(LL).o
	g++ $(LL).o -o $(LL).x
# ./$(LL).x
