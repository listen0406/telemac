#/bin/bash

run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_1/S9.gfortran/r2d_racetrack_carstens.slf f2d_racetrack_carstens_1_mono.slf
run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_1/S9.gfortran/ice_racetrack_carstens.slf fce_racetrack_carstens_1_mono.slf

run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_2/S9.gfortran/r2d_racetrack_carstens.slf f2d_racetrack_carstens_2_mono.slf
run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_2/S9.gfortran/ice_racetrack_carstens.slf fce_racetrack_carstens_2_mono.slf

run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_3/S9.gfortran/r2d_racetrack_carstens.slf f2d_racetrack_carstens_1_multi.slf
run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_3/S9.gfortran/ice_racetrack_carstens.slf fce_racetrack_carstens_1_multi.slf

run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_4/S9.gfortran/r2d_racetrack_carstens.slf f2d_racetrack_carstens_2_multi.slf
run_telfile.py alter -f -1 vnv_racetrack_carstens/vnv_4/S9.gfortran/ice_racetrack_carstens.slf fce_racetrack_carstens_2_multi.slf
