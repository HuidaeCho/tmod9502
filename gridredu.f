
*                                                                               
C***********************************************************************         
C  GRIDATB_Reduce                                                                              
C  PROGRAM TO REDUCE THE SIZE OF A DTM MATRIX BY SAMPLING EVERY Nth POINT
C                                                                               
C  VERSION 95.01
C  for MS-DOS PC with EGA graphics and maths co-processor
C
C  Compiled using Lahey Fortran77 and Grafmatic Graphics
C
C
C  Originally written by Keith Beven 1995
C***********************************************************************         
C  This program is distributed freely with only two conditions.
C
C  1. In any use for commercial or paid consultancy purposes a 
C     suitable royalty agreement must be negotiated with Lancaster 
C     University (Contact Keith Beven)
C
C  2. In any publication arising from use for research purposes the
C     source of the program should be properly acknowledged and a 
C     pre-print of the publication sent to Keith Beven at the address
C     below.
C
C  All rights retained 1993
C  Keith Beven
C  Centre for Research on Environmental Systems and Statistics
C  Institute of Environmental and Biological Sciences
C  Lancaster University, Lancaster LA1 4YQ, UK
C
C  Tel: (+44) 1524 593892  Fax: (+44) 1524 593985
C  Email:  K.Beven@UK.AC.LANCASTER
C  
C****************************************************************
*                                                                               
*                                                                               
      CHARACTER*15 ELEVFILE,MAPFILE
      CHARACTER*80 TITLE
      COMMON/MAP/NX,NY,E(200,200),F(100,100)
*
      Write(6,1002)
 1002 Format(/////,1x,'GRIDREDU Version: 95.01'/////////
     11x,'Centre for Research on Environmental Systems and Statistics'/
     21x,'Lancaster University, Lancaster LA1 4YQ, UK'/////)
      Write(6,602)
  602 format(/1x,'                       Press return to continue'/)
      Read(5,*)

*  Read in and open data files
      WRITE(6,610)
  610 Format(1x,' Input name of raw data file : ')
      READ(5,*)ELEVFILE
   30 WRITE(6,611)
  611 Format(1x,' Input name of output file : ')
      READ(5,*)MAPFILE
      OPEN(4,file=elevfile,status='old',err = 499)
      OPEN(7,file=mapfile,status='new',err = 498)
*
*
*  READ IN ORIGINAL DATA MATRIX
      READ(4,"(A)")TITLE                                                       
      READ(4,*)Nx,Ny,DX
							     
      DO 9 J=1,NY                                                               
*
*  READS ELEVATIONS BY ROWS STARTING FROM BOTTOM LEFT HAND CORNER               
      READ(4,*)(E(I,J),I=1,NX)                                                
    9 CONTINUE                                                                  

      Write(6,612)ELEVFILE,Title,NX,NY
  612 Format('  This program will sample every Nth point in a data'/ 
     1       '  matrix in both X and Y directions'//
     1       '  Original data file is : ',A/2x,A/
     1       '  with NX = ',I4,'  and NY = ',I4//
     1       '  Input the value of N required : ')
      Read(5,*)N
      NX1 = NX / N  - 1
      NY1 = NY / N  - 1
      Dx = Dx * N
      Write(6,613)Mapfile,Title,NX1,NY1
  613 Format(//'  New data file will be : ',A/2x,A/
     1       '  with NX = ',I4,'  and NY = ',I4///
     1       '             Press <Return> to continue ....')
      Read(5,*)
      Write(7,700)title
  700 format(A)
      Write(7,701)Nx1,Ny1,Dx
  701 format(2i6,f10.2)

*                                                                               
      J = 0
      DO 10 JY=1,NY1                                                              
      J = N * (JY-1) + 1
      I = 0
      DO 11 IX=1,NX1                                                              
      I = N * (IX-1) + 1
      F(IX,JY)=E(I,J)                                                            
   11 CONTINUE   
   10 CONTINUE                                                                  
      Do 20 j=1,ny1
      Write(7,702)(F(I,J),I=1,NX1)
  702 Format(8F10.3)
   20 continue
      Write(6,614)Mapfile
  614 Format(1x,'  Data written to ',A/) 
*                                                                               
*                                                                               
*                                                                               
      STOP                              
  498 Write(6,603)    
  603 Format(1x,'******************************************'/
     1       1x,'Output file already exists - try again....'/
     2       1x,'******************************************')
      GoTo 30
  499 write(6,604)
  604 format(1x'*******************************************'/
     1       1x,'Input Elevation File does not exist -'/
     2       1x,'       Failing gracefully!'/
     3       1x,'******************************************'/)
      STOP
      END                                                                       
*                                                                               
************************************************************************
								    
