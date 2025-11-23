*                                                                               
C***********************************************************************         
C  GRIDCONV                                                                            
C  PROGRAM TO TRANSFORM GRIDDED MATRIX DATA FROM I,J,E FORMAT               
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
      Character*1 Yes
      CHARACTER*15 ELEVFILE,ROWFILE
      CHARACTER*80 TITLE
      COMMON/MAP/Title,NX,NY,E(200,200)
      
*
      Write(6,1002)
 1002 Format(/////,1x,'GRIDCONV Version: 95.01'/////////
     11x,'Centre for Research on Environmental Systems and Statistics'/
     21x,'Lancaster University, Lancaster LA1 4YQ, UK'/////)
      Write(6,602)
  602 format(/1x,'                       Press return to continue'/)
      Read(5,*)
*  Read in and open data files
      WRITE(6,610)
  610 Format(1x,' Input name of datafile : ')
      READ(5,*)ELEVFILE
      OPEN(4,file=elevfile,status='old',err = 499)
      Write(6,620)
  620 Format(1x,
     1  '  Are pixel coordinates already in integer (I,J) form ? ')
      Read(5,*)Yes
      If(Yes.EQ.'Y'.OR.Yes.EQ.'y')Then
	  IJ = 1
      Else
	  IJ = 0
	  Write(6,622)
  622 Format(1x,
     1    '  *****************************************************'/
     1 1x,'  (X,Y) Cordinates will be scaled by DX to (I,J) Form'/
     1 1x,'  First line of input file should be a title'/
     1 1x,'  Second line should be in form Xmin,Xmax,Ymin,Ymax,DX'/
     1 1x,'  *****************************************************')
      Endif
*
*  READ IN HEADER DATA
      READ(4,"(A)")TITLE                                                       
      IF(IJ.EQ.1)Then
	  READ(4,*)Nx,Ny,DX
      ELse
	  Read(4,*)Xmin,Xmax,Ymin,Ymax,DX
	  NX = 1 + (Xmax - Xmin)/DX
	  NY = 1 + (Ymax - Ymin)/DX
      Endif
      IF(NX.GT.200)GoTo 497
      IF(NY.GT.200)GoTo 497
*
*  Initialise and fill elevation array
      Do 90 I=1,NX
      Do 90 J=1,NY
   90 E(I,J)=9999.9
*
      Write(6,611)
  611 Format(1x,' Input name of new row by row file : ')
      Read(5,*)ROWFILE
      Open(8,file=Rowfile, status = 'new', err = 498)
*                                                                               
      Write(8,"(A)")TITLE
      Write(8,800)Nx,Ny,Dx
  800 Format(2I6,F10.2)
							     
      DO 9 I=1,NX                                                               
      DO 9 J=1,NY
*
*  READS VALUES IN I,J,E Format               
      IF(IJ.EQ.1)Then
	  READ(4,*)IX,JY,E(IX,JY)                                                
      ELSE
	  READ(4,*)X,Y,ELEVTN
	  IX= 1 +(X - Xmin)/DX
	  JY=1 + (Y - Ymin)/DX
	  E(IX,JY) = ELEVTN
      ENDIF
      If(E(IX,JY).LT.0.)E(IX,JY)=9999.9
      
    9 CONTINUE                                                                  
*
      Do 10 J=1,NY
*
*  WRITES VALUES BY ROWS STARTING FROM BOTTOM LEFT CORNER
      Write(8,801)(E(I,J),I=1,NX)
  801 Format(8f10.2)
   10 Continue
*    
      STOP
  497 Write(6,623)
  623 Format(1x,'*******************************************'/    
     1       1x,'  Array bounds greater thatn limit of 200 '/
     1       1x,'        Failing gracefully!'/
     1       1x,'*******************************************')
      Stop
  498 write(6,605)
  605 format(1x,'*******************************************'/
     1       1x,'     Output Filename already exists .....'/
     1       1x,'              Try again!'/
     1       1x,'*******************************************')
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





