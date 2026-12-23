make clean
make -B  libsampling.a
make -B  libenkfanalysis.a
make -B DP=1 GFORTRAN=1
