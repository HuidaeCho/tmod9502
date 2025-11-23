*                                                                               
C***********************************************************************         
C  GRIDTRAN                                                                            
C  PROGRAM TO TRANSFORM GRIDDED MATRIX DATA FROM COL BY COL FORMAT               
C  TO ROW BY ROW FORMAT
C                                                                               
C  VERSION 95.01
C  for MS-DOS PC with EGA graphics and maths co-processor
C
C  Compiled using Lahey Fortran77 and Grafmatic Graphics
C
C
C  Originally written by Keith Beven 1993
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
      CHARACTER*15 ELEVFILE,ROWFILE
      CHARACTER*80 TITLE
      COMMON/MAP/Title,NX,NY,E(200,200)
      
*
      Write(6,1002)
 1002 Format(/////,1x,'GRIDTRAN Version: 95.01'/////////
     11x,'Centre for Research on Environmental Systems and Statistics'/
     21x,'Lancaster University, Lancaster LA1 4YQ, UK'/////)
      Write(6,602)
  602 format(/1x,'                       Press return to continue'/)
      Read(5,*)
*  Read in and open data files
      WRITE(6,610)
  610 Format(1x,'Input name of col by col file : ')
      READ(5,*)ELEVFILE
      OPEN(4,file=elevfile,status='old',err = 499)
   40 Write(6,611)
  611 Format(1x,'Input name of new row by row file : ')
      Read(5,*)ROWFILE
      Open(8,file=Rowfile, status = 'new', err = 498)
*                                                                               
*  READ IN HEADER DATA
      READ(4,"(A)")TITLE                                                       
      READ(4,*)Nx,Ny,DX
      Write(8,"(A)")TITLE
      Write(8,800)Nx,Ny,Dx
  800 Format(2I6,F10.2)
							     
      DO 9 I=1,NX                                                               
*
*  READS VALUES BY COLUMNS STARTING FROM BOTTOM LEFT HAND CORNER               
      READ(4,*)(E(I,J),J=1,NY)                                                
    9 CONTINUE                                                                  
*
      Do 10 J=1,NY
*
*  WRITES VALUES BY ROWS STARTING FROM BOTTOM LEFT CORNER
      Write(8,801)(E(I,J),I=1,NX)
  801 Format(8f10.2)
   10 Continue
*    
      Write(6,613)Rowfile
  613 Format(1x,' Output file written to ',A/)
      Read(5,*)
      STOP
  498 write(6,605)
  605 format(1x,'*******************************************'/
     1       1x,'     Output Filename already exists .....'/
     1       1x,'              Try again!'/
     1       1x,'*******************************************')
      GoTo 40
  499 write(6,604)
  604 format(1x'*******************************************'/
     1       1x,'      Input File does not exist -'/
     2       1x,'         Failing gracefully!'/
     3       1x,'******************************************'/)
      STOP
      END                                                                       
*                                                                               
*                                                                               
************************************************************************





