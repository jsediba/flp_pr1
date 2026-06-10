################################################################################
## FLP Project 1
## File: Makefile
## Descrition: Makefile for the FLP project 1

## Author: Jakub Šediba (xsedib00)
## Email: xsedib00@stud.fit.vutbr.cz
## Year: 2025
################################################################################

GHC = ghc
SRC = src/flp-fun.hs src/task1.hs src/task2.hs src/tree.hs src/misc.hs
EXEC = flp-fun


all: $(EXEC)

$(EXEC): $(SRC)
	$(GHC) -o $(EXEC) $(SRC) -Wall

pack:
	tar -czvf xsedib00_flp1.tar.gz src/*.hs Makefile

clean:
	rm -f $(EXEC) src/*.hi src/*.o
