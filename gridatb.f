
*                                                                               
C***********************************************************************         
C  GRIDATB                                                                             
C  PROGRAM TO CALCULATE A/TANB VALUES FROM GRIDDED ELEVATION DATA               
C                                                                               
C  VERSION 95.01
C  for MS-DOS PC with EGA graphics and maths co-processor
C
C  Compiled using Lahey Fortran77 and Grafmatic Graphics
C
C
C  Originally written by Keith Beven 1983, revised for distribution
C  1993,1995                                                                                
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
      CHARACTER*15 ELEVFILE,ATBFILE,MAPFILE
      CHARACTER*80 TITLE
      COMMON/MAP/NX,NY,E(2000,2000),ATB(2000,2000),A(2000,2000)                                 
      DIMENSION AC(30),ST(30),Y(30)
*
      Write(6,1002)
 1002 Format(/////,1x,'GRIDATB Version: 95.01'/////////
     11x,'Centre for Research on Environmental Systems and Statistics'/
     21x,'Lancaster University, Lancaster LA1 4YQ, UK'/////)
      Write(6,602)
  602 format(/1x,'                       Press return to continue'/)
      Read(5,*)
*  Read in and open data files
      WRITE(6,610)
  610 Format(1x,'Input name of raw elevation file : ')
      READ(5,*)ELEVFILE
      WRITE(6,611)
  611 Format(1x,'Input name of output ln(a/tanB) map file : ')
      READ(5,*)MAPFILE
      WRITE(6,612)
  612 Format(1x,'Input name of output and ln(a/tanB) ditn file : ')
      READ(5,*)ATBFILE
      OPEN(4,file=elevfile,status='old',err = 499)
      OPEN(7,file=mapfile)
      OPEN(8,file=atbfile)
*                                                                               
*  READ IN ELEVATION DATA
      READ(4,"(A)")TITLE                                                       
      READ(4,*)Nx,Ny,DX
      Write(7,700)title
      Write(8,700)title
  700 format(A)
      Write(7,701)Nx,Ny,Dx
  701 format(2i6,f6.1)
							     
      DO 9 J=1,NY                                                               
*
*  READS ELEVATIONS BY ROWS STARTING FROM BOTTOM LEFT HAND CORNER               
      READ(4,*)(E(I,J),I=1,NX)                                                
    9 CONTINUE                                                                  
c  400 FORMAT(2I6,F6.1)                                                          
c  401 FORMAT(8F10.1)                                                            
*                                                                               
*  SET ALL NON-CATCHMENT A/TANB VALUES TO 99999 AND ALL CATCHMENT VALUES        
*  TO -9.9.  SET ALL A VALUES TO DX*DX                                          
      NATB=0                                                                    
      DO 10 I=1,Nx                                                              
      DO 10 J=1,Ny                                                              
      A(I,J)=DX*DX                                                              
      IF(E(I,J).GE.9999.)THEN                                                   
	  NATB=NATB+1                                                           
	  ATB(I,J)=E(I,J)                                                       
      ELSE                                                                      
	  ATB(I,J)=-9.9                                                         
      ENDIF                                                                     
   10 CONTINUE                                                                  
*                                                                               
*                                                                               
*                                                                               
*  CALCULATE A/TANB VALUES FOR CATCHMENT GRID SQUARES                           
      CALL ATANB(DX,NATB)                                                 
*                                                                               
*  Calculate ATANB histogram for use in TOPMODEL
      NAC = 30
c  find limits
      atbmax = 0.        
      atbmin = 9999.

      do 20 i=1,nx
      do 20 j=1,ny
      if(atb(i,j).lt.9999.)then
	  if(atb(i,j).gt.atbmax)atbmax = atb(i,j)
	  if(atb(i,j).lt.atbmin)atbmin = atb(i,j)
      endif
   20 continue
c
      datb = (atbmax-atbmin)/(NAC-1)
c
c  Initialise histogram count 
      do 15 i = 1,NAC
   15 y(i) = 0.
c
      total = 0.
      do 30 i=1,nx
      do 30 j=1,ny
      if(atb(i,j).lt.9999.)then
	  index = int((atb(i,j)-atbmin)/datb)+1
	  if(index.gt.nac-1)index=nac-1
	  y(index)=y(index)+1
	  total = total + 1
      endif
   30 continue
*
      ac(1)=0.
      st(1)=atbmax
      do 40 i=2,nac       
      ac(i)= y(nac-i+1)/total     
      st(i)=atbmax-(i-1)*datb
   40 continue
      write(8,800)nac
  800 format(i6)
      Write(8,801)(AC(i),ST(i),i=1,NAC)
  801 format(2f10.5)
						      
*                                                                               
      STOP                              
  499 write(6,604)
  604 format(1x'*******************************************'/
     1       1x,'Input Elevation File does not exist -'/
     2       1x,'       Failing gracefully!'/
     3       1x,'******************************************'/)
      STOP
      END                                                                       
*                                                                               
*                                                                               
      SUBROUTINE ATANB(DX,NATB)                                           
      COMMON/MAP/NX,NY,E(2000,2000),ATB(2000,2000),A(2000,2000)                                 
      DIMENSION ROUTE(9),TANB(9)                                                
*                                                                               
      DX2=1/(1.414*DX)                                                          
      DX1=1/DX                                                                  
      NSINK=0                                                                   
      ITER=0       
      Write(6,698)
  698 Format(1x,'Subroutine ATB - counting iterations......')                                                             
      NXNY=NX*NY
*                                                                               
   50 CONTINUE                                                                  
      iter=iter+1                                                               
      onatb=natb
      Write(6,699)iter,natb,nxny,(100.0*natb)/nxny
  699 format(3i8,f8.3,'%')
*                                                                               
*  LOOP THROUGH GRID SQUARES...CHECK IF THERE IS AN UPSLOPE ELEMENT THAT        
*  DOES NOT HAVE AN ATANB VALUE.....IF SO, THEN CANNOT CARRY OUT ELEMENT        
*  CALCULATIONS.   CONTINUE ITERATIONS UNTIL NATB=NX*NY                         
*                                                                               
      DO 10 I=1,NX                                                              
      DO 10 J=1,NY                                                              
*                                                                         
*      
*  SKIP NON-CATCHMENT GRID SQUARES                                              
      IF(E(I,J).GE.9999.)GO TO 10                                               
*                                                                               
*  SKIP SQUARES ALREADY DONE                                                    
      IF(ATB(I,J).GT.-9.)GO TO 10                                               
*                                                                               
*  CHECK THE 8 POSSIBLE FLOW DIRECTIONS FOR UPSLOPE ELEMENTS WITHOUT            
*  AN ATANB VALUE                                                               
      IF(I-1.GE.1)THEN                                                          
	  IF(J-1.GE.1)THEN                                                      
	      IF(E(I-1,J-1).GT.E(I,J).AND.ATB(I-1,J-1).LT.0.)GO TO 10           
	  ENDIF                                                                 
	  IF(E(I-1,J).GT.E(I,J).AND.ATB(I-1,J).LT.0.)GO TO 10                   
	  IF(J+1.LE.NY)THEN                                                     
	      IF(E(I-1,J+1).GT.E(I,J).AND.ATB(I-1,J+1).LT.0.)GO TO 10           
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(J-1.GE.1.)THEN                                                         
	  IF(E(I,J-1).GT.E(I,J).AND.ATB(I,J-1).LT.0.)GO TO 10                   
      ENDIF                                                                     
      IF(J+1.LE.NY)THEN                                                         
	  IF(E(I,J+1).GT.E(I,J).AND.ATB(I,J+1).LT.0.)GO TO 10                   
      ENDIF                                                                     
      IF(I+1.LE.NX)THEN                                                         
	  IF(J-1.GE.1)THEN                                                      
	      IF(E(I+1,J-1).GT.E(I,J).AND.ATB(I+1,J-1).LT.0.)GO TO 10           
	  ENDIF                                                                 
	  IF(E(I+1,J).GT.E(I,J).AND.ATB(I+1,J).LT.0.)GO TO 10                   
	  IF(J+1.LE.NY)THEN                                                     
	      IF(E(I+1,J+1).GT.E(I,J).AND.ATB(I+1,J+1).LT.0.)GO TO 10           
	  ENDIF                                                                 
      ENDIF                                                                     
*                                                                               
*  THERE ARE NO UPSLOPE ELEMENTS WITHOUT AN A/TANB VALUE.....START              
*  CALCULATIONS USING CURRENT VALUE OF A                                        
*                                                                               
*  FIND THE OUTFLOW DIRECTIONS AND CALCULATE THE SUM OF WEIGHTS USING          
*  (TANB *CONTOUR LENGTH) WHERE CONTOUR LENGTH IS 0.5*DX FOR CARDINAL           
*  DIRECTIONS AND 0.354*DX FOR DIAGONAL DIRECTIONS                              
*                                                                               
      SUM=0.                                                                    
      DO 12 K=1,9                                                               
   12 ROUTE(K)=0.                                                               
      NROUT=0                                                                   
      IF(I-1.GE.1)THEN                                                          
	  IF(J-1.GE.1)THEN                                                      
	      IF(E(I-1,J-1).LT.E(I,J))THEN                                      
		  TANB(1)=(E(I,J)-E(I-1,J-1))*DX2                               
		  ROUTE(1)=0.354*DX*TANB(1)                                     
		  SUM=SUM+ROUTE(1)                                              
		  NROUT=NROUT+1                                                 
	      ENDIF                                                             
	  ENDIF                                                                 
	  IF(E(I-1,J).LT.E(I,J))THEN                                            
	      TANB(2)=(E(I,J)-E(I-1,J))*DX1                                     
	      ROUTE(2)=0.5*DX*TANB(2)                                           
	      SUM=SUM+ROUTE(2)                                                  
	      NROUT=NROUT+1                                                     
	  ENDIF                                                                 
	  IF(J+1.LE.NY)THEN                                                     
	      IF(E(I-1,J+1).LT.E(I,J))THEN                                      
		  TANB(3)=(E(I,J)-E(I-1,J+1))*DX2                               
		  ROUTE(3)=0.354*DX*TANB(3)                                      
		  SUM=SUM+ROUTE(3)                                              
		  NROUT=NROUT+1                                                 
	      ENDIF                                                             
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(J-1.GE.1)THEN                                                          
	  IF(E(I,J-1).LT.E(I,J))THEN                                            
	      TANB(4)=(E(I,J)-E(I,J-1))*DX1                                     
	      ROUTE(4)=0.5*DX*TANB(4)                                           
	      SUM=SUM+ROUTE(4)                                                  
	      NROUT=NROUT+1                                                     
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(J+1.LE.NY)THEN                                                         
	  IF(E(I,J+1).LT.E(I,J))THEN                                            
	      TANB(6)=(E(I,J)-E(I,J+1))*DX1                                     
	      ROUTE(6)=0.5*DX*TANB(6)                                           
	      SUM=SUM+ROUTE(6)                                                  
	      NROUT=NROUT+1                                                     
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(I+1.LE.NX)THEN                                                         
	  IF(J-1.GE.1)THEN                                                      
	      IF(E(I+1,J-1).LT.E(I,J))THEN                                      
		  TANB(7)=(E(I,J)-E(I+1,J-1))*DX2                               
		  ROUTE(7)=0.354*DX*TANB(7)                                     
		  SUM=SUM+ROUTE(7)                                              
		  NROUT=NROUT+1                                                 
	      ENDIF                                                             
	  ENDIF                                                                 
	  IF(E(I+1,J).LT.E(I,J))THEN                                            
	      TANB(8)=(E(I,J)-E(I+1,J))*DX1                                     
	      ROUTE(8)=0.5*DX*TANB(8)                                           
	      SUM=SUM+ROUTE(8)                                                  
	      NROUT=NROUT+1                                                     
	  ENDIF                                                                 
	  IF(J+1.LE.NY)THEN                                                     
	      IF(E(I+1,J+1).LT.E(I,J))THEN                                      
		  TANB(9)=(E(I,J)-E(I+1,J+1))*DX2                               
		  ROUTE(9)=0.354*DX*TANB(9)                                     
		  SUM=SUM+ROUTE(9)                                              
		  NROUT=NROUT+1                                                 
	      ENDIF                                                             
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(NROUT.EQ.0)THEN                                                        
*                                                                               
*  NO DOWNSLOPE DIRECTION MUST BE AN INTERNAL SINK OR AN OUTFLOW NODE ON        
*  THE BOUNDARY                                                                 
      WRITE(8,601)I,J                                                           
  601 FORMAT(1X,'SINK OR BOUNDARY NODE AT',2I6)                                 
      NSINK=NSINK+1                                                             
C                                                                               
*  ASSUME THAT THERE IS A CHANNEL OF LENGTH DX RUNNING MIDWAY THROUGH           
*  THE SINK OR BOUNDARY NODE.  TAKE AVERAGE INFLOW SLOPE ANGLE TO REPRES        
*  TANB AND A/(2DX) TO REPRESENT a.                                             
      SUMTB=0.                                                                  
      NSLP=0.                                                                   
      IF(I-1.GE.1)THEN                                                          
	  IF(J-1.GE.1)THEN                                                      
	      IF(E(I-1,J-1).LT.9999.)THEN                                       
	      SUMTB=SUMTB+(E(I-1,J-1)-E(I,J))*DX2                               
	      NSLP=NSLP+1                                                       
	      ENDIF                                                             
	  ENDIF                                                                 
	  IF(E(I-1,J).LT.9999.)THEN                                             
	  SUMTB=SUMTB+(E(I-1,J)-E(I,J))*DX1                                     
	  NSLP=NSLP+1                                                           
	  ENDIF                                                                 
	  IF(J+1.LE.NY)THEN                                                     
	      IF(E(I-1,J+1).LT.9999.)THEN                                       
	      SUMTB=SUMTB+(E(I-1,J+1)-E(I,J))*DX2                               
	      NSLP=NSLP+1                                                       
	      ENDIF                                                             
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(J-1.GE.1)THEN                                                          
	  IF(E(I,J-1).LT.9999.)THEN                                             
	  SUMTB=SUMTB+(E(I,J-1)-E(I,J))*DX1                                     
	  NSLP=NSLP+1                                                           
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(J+1.LE.NY)THEN                                                         
	  IF(E(I,J+1).LT.9999.)THEN                                             
	  SUMTB=SUMTB+(E(I,J+1)-E(I,J))*DX1                                     
	  NSLP=NSLP+1                                                           
	  ENDIF                                                                 
      ENDIF                                                                     
      IF(I+1.LE.NX)THEN                                                         
	  IF(J-1.GE.1)THEN                                                      
	       IF(E(I+1,J-1).LT.9999.)THEN                                      
	       SUMTB=SUMTB+(E(I+1,J-1)-E(I,J))*DX2                              
	       NSLP=NSLP+1                                                      
	       ENDIF                                                            
	  ENDIF                                                                 
	  IF(E(I+1,J).LT.9999.)THEN                                             
	  SUMTB=SUMTB+(E(I+1,J)-E(I,J))*DX1                                     
	  NSLP=NSLP+1                                                           
	  ENDIF                                                                 
	  IF(J+1.LE.NY)THEN                                                     
	       IF(E(I+1,J+1).LT.9999.)THEN                                      
	       SUMTB=SUMTB+(E(I+1,J+1)-E(I,J))*DX2                              
	       NSLP=NSLP+1                                                      
	       ENDIF                                                            
	  ENDIF                                                                 
      ENDIF                                                                     
*                                                                               
*  CALCULATE AVERAGE INFLOW SLOPE ANGLE                                         
      SUMTB=SUMTB/NSLP                                                          
      IF(SUMTB.GT.0.000001)THEN                                                 
      ATB(I,J)=A(I,J)/(2*DX*SUMTB)                                              
      ATB(I,J)=ALOG(ATB(I,J))                                                   
      ELSE                                                                      
      ATB(I,J)=9999.9                                                           
      ENDIF                                                                     
      NATB=NATB+1                                                               
*  THESE NODES ARE IGNORED IN ATANB CALCULATIONS                                
      GO TO 10                                                                  
      ENDIF                                                                     
*                                                                               
*                                                                               
*  CALCULATE WEIGHTED AVERAGE A/TANB VALUE                                      
*        
*  NB. This formulation uses contour length distance weights for the        
*      cardinal directions of 0.5 and for the diagonal directions of        
*      0.354.  The  upslope flow area is distributed in the downslope        
*      flow directions proportionally to tanb(i)*cld(i) where cld is        
*      the contour length distance, so that:        
*           A = A1 + A2 + A3 ....downslope directions only        
*             = C * ( tanb(1)*cld(1) + tanb(2)*cld(2) ....)        
*      or  C  = A / sum of (tanb(i)*cld(i))        
*      and A1 = A * C * tanb(1) * cld(1)        
*          A2 = A * C * tanb(2) * cld(2)  etc        
*      To calculate a/tanb for this grid square a value of tanb is        
*      calculated based on the same distance weights so that        
*        tanb =  sum of (tanb(i)*cld(i)) / sum of (cld(i))        
*                   (....downslope directions only...)        
*      then the value of a/tanb for this square will be        
*        ATB  = A / (sum of (cld(i)) * tanb)        
*             = A / (sum of (tanb(i)*cld(i))        
*             = C        
      C=A(I,J)/SUM                                                              
      ATB(I,J)=ALOG(C)                                                          
      NATB=NATB+1                                                               
										
      IF(I-1.GE.1)THEN                                                          
	  IF(J-1.GE.1)A(I-1,J-1)=A(I-1,J-1)+C*ROUTE(1)                          
	  A(I-1,J)=A(I-1,J)+C*ROUTE(2)                                          
	  IF(J+1.LE.NY)A(I-1,J+1)=A(I-1,J+1)+C*ROUTE(3)                         
      ENDIF                                                                     
      IF(J-1.GE.1)A(I,J-1)=A(I,J-1)+C*ROUTE(4)                                  
      IF(J+1.LE.NY)A(I,J+1)=A(I,J+1)+C*ROUTE(6)                                 
      IF(I+1.LE.NX)THEN                                                         
	  IF(J-1.GE.1)A(I+1,J-1)=A(I+1,J-1)+C*ROUTE(7)                          
	  A(I+1,J)=A(I+1,J)+C*ROUTE(8)                                          
	  IF(J+1.LE.NY)A(I+1,J+1)=A(I+1,J+1)+C*ROUTE(9)                         
      ENDIF                                                                     
   10 CONTINUE                                                                  
      IF(NATB.LT.NXNY.AND.NATB.NE.ONATB)GO TO 50                                                 
      DO 20 J=1,NY                                                              
      WRITE(7,701)(ATB(I,J),I=1,NX)                                             
   20 CONTINUE                                                                  
  701 FORMAT(8F10.4)                                                            
      WRITE(8,602)ITER,NSINK                                                    
  602 FORMAT(///1X,'NUMBER OF ITERATIONS REQUIRED FOR A/TANB CALCS',I6/         
     1  1X,'NUMBER OF SINK NODES',I6)                                           
      RETURN                                                                    
      END                                                                       
*                                                                               
*                                                                               

