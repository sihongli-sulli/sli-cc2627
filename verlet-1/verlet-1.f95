PROGRAM verlet
  IMPLICIT NONE
  INTEGER :: k
  REAL :: fx,fy,fz,vx,vy,vz,x,y,z,ax,ay,az,t,axn,ayn,azn,yn,vyn
  REAL,PARAMETER :: tau=0.2,m=1.0

  x=0.0
  y=0.0
  z=0.0
  vx=0.0
  vy=0.0
  vz=0.0
  fx=0.0
  fy=0.1
  fz=0.0
  ax=fx/m
  ay=fy/m
  az=fz/m

  do k=1,600
     t=tau*k
     x=x+vx*tau+0.5*ax*tau**2
     y=y+vy*tau+0.5*ay*tau**2
     z=z+vz*tau+0.5*az*tau**2
     ! here, in general, forces may change
     ! fx = ...
     ! fy = ...
     ! fz = ...
     axn=fx/m
     ayn=fy/m
     azn=fz/m
     vx=vx+0.5*(ax+axn)*tau
     vy=vy+0.5*(ay+ayn)*tau
     vz=vz+0.5*(az+azn)*tau
     ax=axn
     ay=ayn
     az=azn
     yn=0.5*(fy/m)*t**2
     vyn=(fy/m)*t
     print *,k,t,x,y,z,vx,vy,vz,yn,vyn
  end do
  END PROGRAM verlet
