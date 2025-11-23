*                                                                               
C***********************************************************************         
C  GRIDATB_SINK                                                                             
C  PROGRAM TO IDENTIFY AND CORRECT SINK VALUES FROM GRIDDED ELEVATION DATA               
C                                                                               
C  VERSION 95.01
C  for MS-DOS PC with EGA graphics and maths co-processor
C
C  Compiled using Lahey Fortran77 and Grafmatic Graphics
C  NB.....Manual Sink Removal uses calls to Grafmatic Graphics Library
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
C  All rights retained 1995
C  Keith Beven
C  Centre for Research on Environmental Systems and Statistics
C  Institute of Environmental and Biological Sciences
C  Lancaster University, Lancaster LA1 4YQ, UK
C
C  Tel: (+44) 1524 593892  Fax: (+44) 1524 593985
C  Email:  K.Beven@Lancaster.AC.UK
C  
C*************************************************************************001
*                                                                               
*  Declaration statements                                                                              
      CHARACTER*15 ELEVFILE
      CHARACTER*1 AM,YES
      CHARACTER*80 TITLE
      Dimension ISink(100), JSink(100)
      COMMON/MAP/NX,NY,E(200,200)
*
      Write(6,1002)
 1002 Format(/////,1x,'SINK Version: 95.01'/////////
     11x,'Centre for Research on Environmental Systems and Statistics'/
     21x,'Lancaster University, Lancaster LA1 4YQ, UK'/////)
      Write(6,602)
  602 format(/1x,'                       Press return to continue'/)
      Read(5,*)
*-------------------------------------------------------------------------002
*  Read in and open data files
      WRITE(6,610)
  610 Format(1x,'  Input name of raw elevation file : ')
      READ(5,*)ELEVFILE
      OPEN(4,file=elevfile,status='old',err = 499)
  111 Continue

*-------------------------------------------------------------------------003
      Write(6,611)
  611 Format(1x,'  Program to remove sinks either automatically '/
     1       1x,'  by increasing elevations by increments of 0.1 m '/
     2       1x,'  or interactively with display of elevations local '/
     3       1x,'  to each sink.....'/
     4       1x,'  *************************************************'//
     5       1x,'  (A)utomatic or (M)anual Sink Removal ? : ')

      Read(5,*)AM
      IF(AM.EQ.'A'.OR.AM.EQ.'a')Then
	  ia = 1
	  Write(6,612)
	  Read(5,*)Ainc
	  Write(6,613)
	  Read(5,*)Amax
  612 Format(1x,'  Input elevation increment : ')
  613 Format(1x,'  Input maximum elevation change : ')
  614 Format(1x,'  ******************************** ')
      GoTo 112
      Else If(AM.EQ.'M'.OR.AM.EQ.'m')Then
	  ia = 0                                                                      
	  GoTo 112
      Else
	  GoTo 111
      Endif
  112 Continue
     
*-------------------------------------------------------------------------004
*  READ IN ELEVATION DATA
      READ(4,"(A)")TITLE                                                       
      READ(4,*)Nx,Ny,DX
      Zmin = 9999.                                                             
      DO 9 J=1,NY                                                               
*
*  READS ELEVATIONS BY ROWS STARTING FROM BOTTOM LEFT HAND CORNER               
      READ(4,*)(E(I,J),I=1,NX)                                                
      DO 9 I = 1,NX
      IF(E(I,J).LT.Zmin)THEN
*         
*  Check for lowest point in matrix
	 Imin = I
	 Jmin = J
	 Zmin = E(I,J)
      Endif
    9 CONTINUE                                                                  

*  Check catchment outlet
       Call Elev(Imin,Jmin,Title,0)
*
      Iter = 0
   80 Continue
*
*-------------------------------------------------------------------------005
*  Start of new iteration
      Iter = Iter + 1
*  Check all sink values        
      NSink=0                                                                    
      DO 10 I=1,Nx                                                              
      DO 10 J=1,Ny                                                              
      IF(I.EQ.Imin.AND.J.EQ.Jmin)Goto 10
      IF(E(I,J).LT.9999.0)THEN                                                   
	  Emin = 9999.0
	  Do 12 IX = -1,1
	  IF(I+IX.LT.1.OR.I+IX.GT.NX)GoTo 12
	  Do 11 JY = -1,1
	     IF(IX.EQ.0.AND.JY.EQ.0)GoTo 11
	     IF(J+JY.LT.1.OR.J+JY.GT.NY)GoTo 11
	     If(E(I+IX,J+JY).LT.Emin)Emin = E(I+IX,J+JY)
   11     CONTINUE 
   12     CONTINUE
	  IF(Emin.GE.E(I,J))THEN
	      NSink = NSink + 1
	      ISink(NSink) = I
	      JSink(NSink) = J
	      IF(NSink.EQ.100)Then
		Write(6,650)
  650           Format(1x,' *************************************'/
     1                 1x,'    Only first 100 sinks saved...... '/
     2                 1x,'    Try Automatic option first ????? '/
     3                 1x,' ************************************')
		GoTo 500
	      Endif
	  Endif
      Endif
   10 CONTINUE                                                                  
  500 CONTINUE 
*-------------------------------------------------------------------------006

      IF(IA.EQ.1)Then
*
*  Automatic Sink Removal Option
*  Check if another iteration needed
	  If(NSink.EQ.0)GOTO 81
*  Write Iteration no and Number of sinks found
	  Write(6,660)Iter,NSink
  660     Format(1x,' Iteration No: ',I3,'  No of Sinks : ',i6)
	  If(Iter*Ainc.GT.Amax)Then
	     Write(6,661)
  661        Format(1x,'  Maximum elevation change exceeded '  
     1              1x,'  ********************************* ')
	     Go To 81
	  Endif
	  Do 25 K=1,NSink
	      I = ISink(K)
	      J = JSink(K)
	      E(I,J) = E(I,J) + Ainc
   25     Continue
*
*  Return for another iteration
	  GoTo 80
*  
       ELSE
*
*-------------------------------------------------------------------------007
*  Manual Sink Removal Option
*                                                                               
*  WRITE NUMBER OF SINKS FOUND                                                                               
       call qsmode(2)
       write(6,662)NSink
  662  Format(1x,'Number of Sink nodes found = ',i6///
     1 '                          Press <Return> to continue ....')
* 
       Read(5,*)
       If(NSink.GT.0)Then
	   Do 20 K = 1, NSink
	      Mode=1
	      CALL ELEV(ISink(K),JSink(K),Title,Mode)
	      If(Mode.EQ.4)GoTo 18
   20      CONTINUE

*                                                                               
*-------------------------------------------------------------------------008
* End of iteration                                                                            
   18     Write(6,670)Iter
  670 Format(//' End of Iteration number',i4//
     1       ' Do you want to check for any remaining sinks (Y/N) ? ' )
	  Read(5,*)Yes
	  If(Yes.EQ.'Y'.OR.Yes.EQ.'y')Goto 80
      Endif
      Endif
   81 Write(6,671)
  671 Format(//' Do you want to save new elevation file (Y/N) ? ')
      Read(5,*)Yes
      IF(Yes.EQ.'N'.OR.Yes.EQ.'n')Stop
      IF(Yes.EQ.'Y'.OR.Yes.EQ.'y')Then
   17     Write(6,672)
  672 Format(' Input new Elevation data filename : ')
	  Read(5,*)Elevfile
	  Open(7,file=elevfile,status='new',err=498)
	  Write(7,700)title
  700 format(A)
	  Write(7,701)Nx,Ny,Dx
  701 format(2i6,f10.4)
	  DO 19 J=1,NY                                                               
*
*  WRITES ELEVATIONS BY ROWS STARTING FROM BOTTOM LEFT HAND CORNER               
	  Write(7,702)(E(I,J),I=1,NX)                                                
   19     CONTINUE                                                                  
  702 FORMAT(8F10.3)                                                            
	  CLOSE(7)
	  STOP
*
*-------------------------------------------------------------------------009
  498     Write(6,605)
  605 format(1x,'*******************************************'/
     1       1x,'   Elevation Filename already exists -'/
     2       1x,'             Try Again!'/
     3       1x,'******************************************'/)
	  GoTo 17
      Endif
      Stop
*                           
  499 write(6,604)
  604 format(1x,'*******************************************'/
     1       1x,'  Input Elevation File does not exist -'/
     2       1x,'         Failing gracefully!'/
     3       1x,'******************************************'/)
      STOP
      END                                                                       
*                                                                               
**************************************************************************010                                                                               
*
       SUBROUTINE ELEV(I,J,Title,Mode)             
       Character*80 Title
       Character*1  Next
       COMMON/MAP/NX,NY,E(200,200)
   30  Call qsmode(16)
       Call qgtxt(80,Title,14,10,280,0)
*
*-------------------------------------------------------------------------011
*
*  Set up display of elevation values centred on I,J
	  I1 = I - 3
	  If(I1.LT.1)I1=1
	  J1 = J - 3
	  If(J1.LT.1)J1=1
	  I2 = I + 3
	  If(I2.GT.NX)I2=NX
	  J2 = J + 3
	  If(J2.GT.NY)J2=NY
	  iinc = 60
	  jinc = 30
	  ic = 100 + 4 * iinc
	  jr = 40 + 4 * jinc
	  Do 11 I3 = I1,I2
	  x3 = float(I3) 
	  icol = ic + iinc * (I3 - I)
	  call qqnput(icol,40,x3,0)
	  Do 11 J3 = J1,J2
	  y3 = float(J3)
	  jrow = jr + jinc * (J3 - J)
	  if(E(I3,J3).GE.9999.0)Then
	      call qgtxt(1,'*',4,icol+35,jrow,0)
	  else
	      call qqnput(icol,jrow,E(I3,J3),2)
	  endif
   11     CONTINUE 
*
*-------------------------------------------------------------------------012
*
*  Draw borders
	  call Qline(360,160,360,180,4)
	  call Qline(360,180,420,180,4)
	  call Qline(420,180,420,160,4)
	  call Qline(420,160,360,160,4)
	  call Qline(170,65,170,270,14)
	  call Qline(170,270,600,270,14)
	  call Qline(600,270,600,65,14)
	  call Qline(600,65,170,65,14)
*
	  do 12 j3=j1,j2
	  icol = 100
	  y3 = float(j3)
	  jrow = jr + jinc * (j3-j)
	  call qqnput(icol,jrow,y3,0)
   12     CONTINUE
      call Qcmov(1,1)
*
*-------------------------------------------------------------------------013
*  Case of catchment outlet node

      If(Mode.EQ.0)THEN
	  Write(6,600)i,j
  600 Format(' Position of catchment outlet at node(',i2,',',i2,
     1')') 
	  Read(5,*)
	  call qsmode(2)
	  return
      Else 
   40     call Qcmov(1,1)
	  Write(6,602)
  602 Format(' (M)ove,(N)ext sink node,(E)nter value or (Q)uit? :')
	  Read(5,*)Next
*-------------------------------------------------------------------------014
*  Case of move to new node

	  If(Next.EQ.'M'.OR.Next.EQ.'m')Then
	      Write(6,603)
  603 Format(' Use Arrow Keys to move to new node........           ')
   14         call qinkey(iextend,key)
	      if(key.EQ.72.AND.j.LT.NY)Then
		 j = j + 1
		 goto 30
	      else if(key.EQ.75.AND.i.GT.1)Then
		 i = i - 1
		 goto 30
	      else if(key.EQ.77.AND.i.LT.NX)Then
		 i = i + 1
		 goto 30
	      else if(key.EQ.80.AND.j.GT.1)Then
		 j = j - 1
		 goto 30
	      else
		 Write(6,604)
  604 Format(' Try again ......                                     ')
		 GoTo 14
	      endif
	  Endif
*-------------------------------------------------------------------------015
*  Return ready for Next identified Sink Node

	  If(Next.EQ.'N'.OR.Next.EQ.'n')Then
		  Mode = 3
		  call qsmode(2)
		  return
	  Endif
*-------------------------------------------------------------------------016
*  Enter new value for this node

	  If(Next.EQ.'E'.OR.Next.EQ.'e')Then
	      Write(6,601)i,j
  601 Format(' Input new value for elevation of node(',i2,',',i2,
     1') : ')
	      read(5,*)e(i,j)
	  Endif
*-------------------------------------------------------------------------017
*  Quit and return

	  If(Next.EQ.'Q'.OR.Next.EQ.'q')Then
		  Mode = 4
		  call qsmode(2)
		  return
	  Endif
	  
	  GoTo 40
      Endif
      end
c*************************************************************************
