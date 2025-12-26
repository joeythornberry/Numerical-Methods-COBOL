#!/bin/bash
for val in $(cat f.txt); do echo -n ${val//.}; done > f.dat
clear && cobc -x INTERPOL.cbl && ./INTERPOL $1
