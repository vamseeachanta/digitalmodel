'''
Author: Sai Venkatesh
Date Updated: 2018-04-16
Objective: Plate Buckling as per DNV ??
Outputs: yes
Running Program: Yes
python plateBuckling.py 
'''

from DataProvision.parameters_Col_All import *
from math import sqrt
from digitalmodel.structural.plate_capacity._legacy_plate import validate_plate, shear_factors

# How to access objects from above dictionaries (also same for JSON format files)
print(plateKLoading["ShearStress"])

# σK_xx,σK_yy,τ_K
validate_plate(l_K, s_K, t_K, D_K, f_K, E_K, p_K,
               σK_xx, σK_yy, τ_K, kappa=k4_K)
x1=s_K/l_K
x2=l_K/s_K
c=(2-x1)
x3=t_K/s_K
x4=s_K/t_K
x5=l_K/t_K

print("The value of ratios is",x1,x2,c,x3,x4,x5)

# FEA Analysis Stress (No Reduction Factor is used in Spreadsheet)
σ_e1=sqrt(σK_xx**2+σK_yy**2-(σK_yy*σK_xx)+(3*τ_K**2))  # Vonmises Stress (σe)

# Characteristic Material Resistance, σk
σ_kx=f_K
σ_ky=f_K
τ_k=f_K/sqrt(3)
σ_e=f_K
print(σ_kx,σ_kx,τ_k ,σ_e)

# Edges Simply supported - Uniform Loading
c_xx=4
c_yy=(1+x1**2)**2
c_τ=(5.34+4*x1**2)
print(c_xx,c_yy,c_τ)

# Elastic Buckling Resistance for each stress direction
x6=3.14159**2*E_K/12/(1-p_K**2) # PI()^2*G38/12/(1-G37^2)
σExx_Simp=x6*c_xx*x3**2
σEyy_Simp=x6*c_yy*x3**2
τE_simp=x6*c_τ*x3**2
print(x6,σExx_Simp,σEyy_Simp,τE_simp)

# Reduced Slenders ratio # σK_xx,σK_yy,τ_K 
λx_simp=sqrt(σ_kx/σExx_Simp)
λy_simp=sqrt(σ_ky/σEyy_Simp)
λτ_simp=sqrt(τ_k/τE_simp)
λe_simp=sqrt(f_K/σ_e1*((abs(σK_xx)/σExx_Simp)**c+(abs(σK_yy)/σEyy_Simp)**c+(abs(τ_K)/τE_simp)**c)**(1/c)) if σ_e1 else 0.0
print(λx_simp,λy_simp,λτ_simp,λe_simp)

# Characteristic Buckling Resistance for serviceability
σscrx_simp=σ_kx/sqrt(1+λx_simp**4)
σscry_simp=σ_ky/sqrt(1+λy_simp**4)
σscrz_simp=τ_k/sqrt(1+λτ_simp**4)
σescr_simp=f_K/sqrt(1+λe_simp**4)
print(σscrx_simp,σscry_simp,σscrz_simp,σescr_simp)

# Usage factor for serviceability check, Simply Supported
ηsx_simp=σK_xx/σscrx_simp
FALSE=σK_yy/σscry_simp
ηsz_simp=abs(τ_K)/σscrz_simp
ηse_simp=σ_e1/σescr_simp
print(ηsx_simp,FALSE,ηsz_simp,ηse_simp)

# Characteristic Buckling Resistance for Ultimate check
σucrx_simp1=(σ_kx/(sqrt(1+λx_simp**4)))
σucrx_simp2=σ_kx/sqrt(2)/λx_simp
if(λx_simp<1):
    print("The value of σucrx_simp1 is ",σucrx_simp1)
else:
    print("The value of σucrx_simp2 is",σucrx_simp2)
σucry_simp1=(σ_ky/(sqrt(1+λy_simp**4)))
σucry_simp2=σ_ky/sqrt(2)/λy_simp
if(λy_simp<1):
    print("The value of σucry_simp1 is ",σucry_simp1)
else:
    print("The value of σucry_simp2 is",σucry_simp2)
σucrz_simp1=(τ_k/(sqrt(1+λτ_simp**4)))
σucrz_simp2=τ_k/sqrt(2)/λτ_simp
if(λτ_simp<1):
    print("The value of σucrz_simp1 is ",σucrz_simp1)
else:
    print("The value of σucrz_simp2 is",σucrz_simp2)
σeucr_simp1=(σ_e/(sqrt(1+λe_simp**4)))
σeucr_simp2=σ_e/sqrt(2)/λe_simp if λe_simp else σ_e
if(λe_simp<1):
    print("The value of σeucr_simp1 is ",σeucr_simp1)
else:
    print("The value of σeucr_simp2 is",σeucr_simp2)

# Usage factor for ultimate check, , Simply Supported
σucrx_simp=σucrx_simp1 if λx_simp<1 else σucrx_simp2
ηux_simp=σK_xx/σucrx_simp
σucry_simp=σucry_simp1 if λy_simp<1 else σucry_simp2
ηuy_simp=σK_yy/σucry_simp
σucrz_simp=σucrz_simp1 if λτ_simp<1 else σucrz_simp2
ηuz_simp=abs(τ_K)/σucrz_simp
σeucr_simp=σeucr_simp1 if λe_simp<1 else σeucr_simp2
ηue_simp=σ_e1/σeucr_simp
print(ηux_simp,ηuy_simp,ηuz_simp,ηue_simp)

# Sides clamped - Uniform Loading
cxx=7.00
cyy=(1+2.5*x1**2+5*x1**4)
cτ=(9+5.6*x1**2)
print(cxx,cyy,cτ)

# Elastic Buckling Resistance for each stress direction
σExx_side=x6*cxx*x3**2
σEyy_side=x6*cyy*x3**2
τE_side=x6*cτ*x3**2
print(σExx_side,σEyy_side,τE_side)

# Reduced Slenders ratio
λx_side=sqrt(σ_kx/σExx_side)
λy_side=sqrt(σ_ky/σEyy_side)
λτ_side=sqrt(τ_k/τE_side)
λe_side=sqrt(f_K/σ_e1*((abs(σK_xx)/σExx_side)**c+(abs(σK_yy)/σEyy_side)**c+(abs(τ_K)/τE_side)**c)**(1/c)) if σ_e1 else 0.0
print(λx_side,λy_side,λτ_side,λe_side)

# Characteristic Buckling Resistance for serviceability
σscrx_side=σ_kx/sqrt(1+λx_side**4)
σscry_side=σ_ky/sqrt(1+λy_side**4)
σscrz_side=τ_k/sqrt(1+λτ_side**4)
σescr_side=f_K/sqrt(1+λe_side**4)
print(σscrx_side,σscry_side,σscrz_side,σescr_side)

# Usage factor for serviceability check, Sides Clamped
ηsx_side=σK_xx/σscrx_side
ηsy_side=σK_yy/σscry_side
ηsz_side=abs(τ_K)/σscrz_side
ηse_side=σ_e1/σescr_side
print(ηsx_side,ηsy_side,ηsz_side,ηse_side)

# Characteristic Buckling Resistance for Ultimate Check
σucrx_side1=σ_kx/(sqrt(1+λx_side**4))
σucrx_side2=σ_kx/sqrt(2)/λx_side
if(λx_side<1):
    print("The value of σucrx_side1 is ",σucrx_side1)
else:
    print("The value of σucrx_side2 is",σucrx_side2)
σucry_side1=σ_ky/(sqrt(1+λy_side**4))
σucry_side2=σ_ky/sqrt(2)/λy_side
if(λy_side<1):
    print("The value of σucry_side1 is ",σucry_side1)
else:
    print("The value of σucry_side2 is",σucry_side2)
σucrz_side1=τ_k/(sqrt(1+λτ_side**4))
σucrz_side2=τ_k/sqrt(2)/λτ_side
if(λτ_side<1):
    print("The value of σucrz_side1 is ",σucrz_side1)
else:
    print("The value of σucrz_side2 is",σucrz_side2)
σeucr_side1=σ_e/(sqrt(1+λe_side**4))
σeucr_side2=σ_e/sqrt(2)/λe_side if λe_side else σ_e
if(λe_side<1):
    print("The value of σeucr_side1 is",σeucr_side1)
else:
    print("The value of σeucr_side2 is",σeucr_side2)


# Usage factor for ultimate check, Sides Clamped
σucrx_side=σucrx_side1 if λx_side<1 else σucrx_side2
ηux_side=σK_xx/σucrx_side
σucry_side=σucry_side1 if λy_side<1 else σucry_side2
ηuy_side=σK_yy/σucry_side
σucrz_side=σucrz_side1 if λτ_side<1 else σucrz_side2
ηuz_side=abs(τ_K)/σucrz_side
σeucr_side=σeucr_side1 if λe_side<1 else σeucr_side2
ηue_side=σ_e1/σeucr_side
print(ηux_side,ηuy_side,ηuz_side,ηue_side)

# Buckling resistance stress in longitudinal direction
λ_p=0.525*x4*sqrt(f_K/E_K)
Cx=(λ_p-0.22)/λ_p**2 if λ_p>0.673 else 1.0
if(λ_p>0.673):
    print("The value for slendrness grater than equal to (0.673)",Cx)
else:
    print("The value is",1)
ϒ_M=1.15
σxrd=Cx*f_K/ϒ_M
print(λ_p,Cx,ϒ_M,σxrd)

# Buckling resistance stress in Transverse direction

λ_c=1.1*x4*sqrt(f_K/E_K)
µ=0.21*(λ_c-0.2)
k1=1 # if(l_c<=0.2): print("the value of k",k) 
k2=1/(2*λ_c**2)*((1+µ+λ_c**2)-sqrt((1+µ+λ_c**2)**2-4*λ_c**2))
k3=1/(2*λ_c**2)+0.07
x7=101325            #H4
x8=1025              #H5
x9=9.81              #H6
x10=0.000145038      #H7
x11=0.001            #H8
p_Sd_pa=101325+1025*D_K*x9
p_Sd_ksi=p_Sd_pa*x10*x11
x12= 2*(x3**2)*f_K       #x7=2*(t_K/s_K)^2*f_y
#IF(0.05*G43-0.75<0,0,0.05*G43-0.75)
h_α1=0.05*x4-0.75
h_α2=max(0.0, h_α1)
if(h_α1<0):
    print(" The value of h_α1 is",0)
else:
    print(" The value of h_α is",h_α2)
Kp1=1
Kp2=1-h_α2*((p_Sd_ksi/f_K)-2*x3**2)
Kp=Kp1 if p_Sd_ksi<=x12 else Kp2
if Kp <= 0:
    raise ValueError("depth leaves no transverse resistance")
print(" The value of Kp is",Kp)
ϒ_M=1.15
σy_R=(1.3*t_K/l_K*sqrt(E_K/f_K)+k4_K*(1-1.3*t_K/l_K*sqrt(E_K/f_K)))*f_K*Kp
σy_rd=σy_R/ϒ_M
print(λ_c,µ,k1,k2,k3,k4_K,p_Sd_pa,p_Sd_ksi,x12,ϒ_M,σy_R,σy_rd)

# Buckling resistance stress in Shear direction
kl_1=5.34+4*(x1)**2
kl_2=5.34*x1**2+4
if(x1<1):
    print("The value of kl_1 is",kl_1)               # Please,kindly check this condition whether it is satifying this coditions.
else:
    print("The value of kl_2  is",kl_2)

λ_w=0.795*x4*sqrt(f_K/(E_K*(kl_1 if x1<1 else kl_2)))
print(λ_w)

C_τ, C_τe = shear_factors(λ_w)
print("The value of C_τ is", C_τ)

ϒ_M=1.15
τ_rd=C_τ/ϒ_M*f_K/sqrt(3)
print("the ϒ_M & τrd values is",ϒ_M,τ_rd)


# Buckling resistance stress in Bi-axial with Shear direction

ci_1=0
ci_2=(1-s_K/(120*t_K))
if(x4>120):
    print("The value of ci_1",ci_1)
else:
    print("The value of ci_2",ci_2)

print("The value of C_τe is", C_τe)
τrd=C_τe/ϒ_M*f_K/sqrt(3)
print("The value of ϒ_M & τrd is",ϒ_M,τrd)

σ_xrd=σxrd
σ_yrd=σy_rd
x15=(σK_xx/σ_xrd)**2+(σK_yy/σ_yrd)**2-(ci_1 if x4>120 else ci_2)*(σK_xx/σ_xrd)*(σK_yy/σ_yrd)+(τ_K/τrd)**2
     
print("The value of DESGIN RESISTANCE longitudinal stress &  transverse stress,Shear stress in plate",σ_xrd,σ_yrd,τ_rd,x15)


# DNV-RP-C201 Usage factor

Longitudinal=σK_xx/σxrd
Transverse=σK_yy/σy_rd
Shear=abs(τ_K)/τ_rd
Biaxial=sqrt(x15)
print(Longitudinal,Transverse,Shear,Biaxial)







    


    











