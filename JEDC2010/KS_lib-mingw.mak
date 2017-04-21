CXX = x86_64-w64-mingw32-g++
CXXFLAGS = -O3 -mthreads -Wall -std=c++11

DIFF = ./sdiff
PRE = ./
MAJOR = 1
MINOR = 0

%.o:           	%.cpp
		$(CXX) $(CXXFLAGS) -c $*.cpp

newmat_lobj = betadev.o bnldev.o gammln.o gasdev.o

libksmat.a:   	$(newmat_lobj)
		$(AR) rcs $@ $(newmat_lobj)

betadev.o:     	betadev.cpp ran1.h

bnldev.o:     	bnldev.cpp ran1.h gammln.cpp

gammln.o:     	gammln.cpp 

gasdev.o:     	gasdev.cpp ran1.h
