#!/bin/bash
FLold="sisyphe/flusec_sis sisyphe/read_sections_sisyphe telemac2d/flusec_t2d  telemac2d/interpmeteo  telemac2d/read_sections_telemac2d  telemac2d/tpxo"

for i in ${FLold} ; do
  if [ -f  ${i}.f ] ; then
      echo "found      :: $i"
      mv ${i}.f ${i}.F
  else
      echo "NOT FOUND  :: $i"
  fi
done
