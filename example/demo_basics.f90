program demo_basics
use M_TUI2, only : set_args, unnamed, sget, iget, rget, lget
   call set_args('--boolean:b F --string:s "Hello World!" --float:f 5.4')
   write(*,*)sget('string'),lget('boolean'),rget('float')
end program demo_basics
