CXX = g++
CXXFLAGS = -O3 -Wall -std=c++11

DIFF = ./sdiff
PRE = ./
MAJOR = 1
MINOR = 0

%.o:           	%.cpp
		$(CXX) $(CXXFLAGS) -c $*.cpp

newmat_lobj = betadev.o bnldev.o datafmt.o gammln.o gasdev.o

libksmat.a:   	$(newmat_lobj)
		$(AR) rcs $@ $(newmat_lobj)

betadev.o:     	betadev.cpp ran1.h

bnldev.o:     	bnldev.cpp ran1.h gammln.cpp

datafmt.o:     	datafmt.cpp 

gammln.o:     	gammln.cpp 

gasdev.o:     	gasdev.cpp ran1.h
