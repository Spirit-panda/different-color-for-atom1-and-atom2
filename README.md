# different-color-for-atom1-and-atom2
structure
program main
        implicit none
        character*130 :: c130
        character :: c
        real*8, dimension(10000,10,4) :: moments        !moments(natom,ens,spin_channel(x,y,z,modulus))
        character*25 :: filein,fileout
        character*25 :: fileout1
        integer :: natom,ens
        integer :: i,j,k
        real :: color_r
        integer :: color, color2, color3, color_g, color_b_purple, color_r_purple


!        print*,'Give input file name (for example, restart.CrInSe30.out)'
!        read*,filein
        open(010,file='inpmom.dat',status='unknown')
        read(010,*) c
        read(010,*) filein

!        read*,j

        open(100,file=filein,status='unknown')
        read(100,*) c130
        read(100,*) c
        read(100,*) c
        read(100,*) c,c,c,c,natom
        read(100,*) c,c,c,c,ens
        read(100,*) c130
        read(100,*) c

        print*, 'number of atoms:',natom,'number of ensembles:',ens

        do i=1,ens
        do j=1,natom
        do k=1,4
        moments(j,i,k)=0.0
        enddo
        enddo
        enddo

        do i=1,ens
        do j=1,natom
        read(100,*) c,c,c,moments(j,i,4),  moments(j,i,1),moments(j,i,2),moments(j,i,3)
        enddo
        enddo

        do i=1,ens
        write(fileout,*) i

        fileout1='MomentsEns'//trim(adjustl(fileout))//'.dat'
        print*, fileout,fileout1
        open(101,file=fileout1,status='unknown')
        write(101,*)  'VECTR'
        do j=1,natom
        write(101,'(I5,3F13.5,A5)') j,(moments(j,i,k),k=1,3),'0'
        write(101,'(I5,A9)') j, ' 0 0 0 0 '
        write(101,'(A10)') ' 0 0 0 0 0'
        enddo

        write(101,'(A10)') ' 0 0 0 0 0'
        p
        write(101,*) 'VECTT'
        do j=1,natom
        if (moments(j,i,4).gt. 5.9) then
                if (moments(j,i,3) .gt. 0) then
                color_r=moments(j,i,3)*255                      ! blue
                color=int(color_r)
                color2=255-color
!                write(104,*) j,'+'
!                print*,j,'+'
!                write(102,'(I5,A6,2I5,A6,A2)') j, ' 0.9  ',color2,color2,' 255  ',' 1'
                write(101,'(I5,A6,2I5,A6,A2)') j, ' 0.9  ',color2,color2,' 255  ',' 1'
                elseif (moments(j,i,3) .lt. 0) then                     ! red
                color_r=moments(j,i,3)*255
                color=abs(int(color_r))
                color2=255-color
!                print*,j,'-'
!                write(105,*) j,'-'
!                write(103,'(I5,A6,A6,2I5,A2)') j,' 0.9  ',' 255  ',color2,color2,' 1'
                write(101,'(I5,A6,A6,2I5,A2)') j,' 0.9  ',' 255  ',color2,color2,' 1'
                !        write(101,'(I5,A7,2I5,A6)') j,' 0.9 ',color,color2,'  0 1 '
                !        write(101,'(I5,A6,A6,I5,A6)') j, ' 0.9  ','   255',color,'   0 1'
                endif
        elseif (moments(j,i,4).lt.3 ) then
                if (moments(j,i,3) .gt. 0) then
                color_g=moments(j,i,3)*255                      ! blue
                color=int(color_r)
                write(101,'(I5,A6,3I5,A2)') j, ' 0.9  ', 0, color_g, 0, ' 1'
                elseif (moments(j,i,3) .lt. 0) then                     ! red
                color_r = int(abs(moments(j,i,3)) * 255)
                write(101,'(I5,A6,2I5,A6,A2)') j, ' 0.9  ', 255,255,color_r, ' 1'
                endif
        endif

        enddo

        enddo




endprogram main



filename: inpmom.dat
#
restart.tbcro300.out




