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


# σG_xx,σG_yy,τ_G
validate_plate(l_G, s_G, t_G, D_G, f_G, E_G, p_G,
               σG_xx, σG_yy, τ_G, kappa=k4_G, gamma=ϒ_M, simple=c_xx, clamped=cxx)
x1=s_G/l_G
x2=l_G/s_G
c=(2-x1)
x3=t_G/s_G
x4=s_G/t_G
x5=l_G/t_G



# FEA Analysis Stress (No Reduction Factor is used in Spreadsheet)
σ_e1=sqrt(σG_xx**2+σG_yy**2-(σG_yy*σG_xx)+(3*τ_G**2))  # Vonmises Stress (σe)

# Characteristic Material Resistance, σk
σ_kx=f_G
σ_ky=f_G
τ_k=f_G/sqrt(3)
σ_e=f_G


# Edges Simply supported - Uniform Loading

c_yy=(1+x1**2)**2
c_τ=(5.34+4*x1**2)


# Elastic Buckling Resistance for each stress direction
x6=3.14159**2*E_G/12/(1-p_G**2) # PI()^2*G38/12/(1-G37^2)
σExx_Simp=x6*c_xx*x3**2
σEyy_Simp=x6*c_yy*x3**2
τE_simp=x6*c_τ*x3**2


# Reduced Slenders ratio # σG_xx,σG_yy,τ_G 
λx_simp=sqrt(σ_kx/σExx_Simp)
λy_simp=sqrt(σ_ky/σEyy_Simp)
λτ_simp=sqrt(τ_k/τE_simp)
λe_simp=sqrt(f_G/σ_e1*((abs(σG_xx)/σExx_Simp)**c+(abs(σG_yy)/σEyy_Simp)**c+(abs(τ_G)/τE_simp)**c)**(1/c)) if σ_e1 else 0.0


# Characteristic Buckling Resistance for serviceability     21
σscrxG_simp=σ_kx/sqrt(1+λx_simp**4)
σscryG_simp=σ_ky/sqrt(1+λy_simp**4)
σscrzG_simp=τ_k/sqrt(1+λτ_simp**4)
σescrG_simp=f_G/sqrt(1+λe_simp**4)


# Usage factor for serviceability check, Simply Supported    1
ηsxG_simp=σG_xx/σscrxG_simp
FALSEG=σG_yy/σscryG_simp
ηszG_simp=abs(τ_G)/σscrzG_simp
ηseG_simp=σ_e1/σescrG_simp


# Characteristic Buckling Resistance for Ultimate check   22
σucrxG_simp1=(σ_kx/(sqrt(1+λx_simp**4)))
σucrx_simp2=σ_kx/sqrt(2)/λx_simp
if(λx_simp<1):
    print("The value of σucrx_simp1 is ",σucrxG_simp1)
else:
    print("The value of σucrx_simp2 is",σucrx_simp2)
σucry_simp1=(σ_ky/(sqrt(1+λy_simp**4)))
σucryG_simp2=σ_ky/sqrt(2)/λy_simp
if(λy_simp<1):
    print("The value of σucry_simp1 is ",σucry_simp1)
else:
    print("The value of σucry_simp2 is",σucryG_simp2)
σucrzG_simp1=(τ_k/(sqrt(1+λτ_simp**4)))
σucrz_simp2=τ_k/sqrt(2)/λτ_simp
if(λτ_simp<1):
    print("The value of σucrz_simp1 is ",σucrzG_simp1)
else:
    print("The value of σucrz_simp2 is",σucrz_simp2)
σeucr_simp1=(σ_e/(sqrt(1+λe_simp**4)))
σeucrG_simp2=σ_e/sqrt(2)/λe_simp if λe_simp else σ_e
if(λe_simp<1):
    print("The value of σeucr_simp1 is ",σeucr_simp1)
else:
    print("The value of σeucr_simp2 is",σeucrG_simp2)

# Usage factor for ultimate check, , Simply Supported   2
σucrxG_simp=σucrxG_simp1 if λx_simp<1 else σucrx_simp2
ηuxG_simp=σG_xx/σucrxG_simp
σucryG_simp=σucry_simp1 if λy_simp<1 else σucryG_simp2
ηuyG_simp=σG_yy/σucryG_simp
σucrzG_simp=σucrzG_simp1 if λτ_simp<1 else σucrz_simp2
ηuzG_simp=abs(τ_G)/σucrzG_simp
σeucrG_simp=σeucr_simp1 if λe_simp<1 else σeucrG_simp2
ηueG_simp=σ_e1/σeucrG_simp


# Sides clamped - Uniform Loading

cyy=(1+2.5*x1**2+5*x1**4)
cτ=(9+5.6*x1**2)


# Elastic Buckling Resistance for each stress direction
σExx_side=x6*cxx*x3**2
σEyy_side=x6*cyy*x3**2
τE_side=x6*cτ*x3**2


# Reduced Slenders ratio
λx_side=sqrt(σ_kx/σExx_side)
λy_side=sqrt(σ_ky/σEyy_side)
λτ_side=sqrt(τ_k/τE_side)
λe_side=sqrt(f_G/σ_e1*((abs(σG_xx)/σExx_side)**c+(abs(σG_yy)/σEyy_side)**c+(abs(τ_G)/τE_side)**c)**(1/c)) if σ_e1 else 0.0


# Characteristic Buckling Resistance for serviceability    23
σscrxG_side=σ_kx/sqrt(1+λx_side**4)
σscryG_side=σ_ky/sqrt(1+λy_side**4)
σscrzG_side=τ_k/sqrt(1+λτ_side**4)
σescrG_side=f_G/sqrt(1+λe_side**4)


# Usage factor for serviceability check, Sides Clamped
ηsxG_side=σG_xx/σscrxG_side
ηsyG_side=σG_yy/σscryG_side
ηszG_side=abs(τ_G)/σscrzG_side
ηseG_side=σ_e1/σescrG_side


# Characteristic Buckling Resistance for Ultimate Check   24
σucrxG_side1=σ_kx/(sqrt(1+λx_side**4))
σucrx_side2=σ_kx/sqrt(2)/λx_side
if(λx_side<1):
    print("The value of σucrx_side1 is ",σucrxG_side1)
else:
    print("The value of σucrx_side2 is",σucrx_side2)
σucry_side1=σ_ky/(sqrt(1+λy_side**4))
σucryG_side2=σ_ky/sqrt(2)/λy_side
if(λy_side<1):
    print("The value of σucry_side1 is ",σucry_side1)
else:
    print("The value of σucry_side2 is",σucryG_side2)
σucrzG_side1=τ_k/(sqrt(1+λτ_side**4))
σucrz_side2=τ_k/sqrt(2)/λτ_side
if(λτ_side<1):
    print("The value of σucrz_side1 is ",σucrzG_side1)
else:
    print("The value of σucrz_side2 is",σucrz_side2)
σeucr_side1=σ_e/(sqrt(1+λe_side**4))
σeucrG_side2=σ_e/sqrt(2)/λe_side if λe_side else σ_e
if(λe_side<1):
    print("The value of σeucr_side1 is",σeucr_side1)
else:
    print("The value of σeucr_side2 is",σeucrG_side2)


# Usage factor for ultimate check, Sides Clamped
σucrxG_side=σucrxG_side1 if λx_side<1 else σucrx_side2
ηuxG_side=σG_xx/σucrxG_side
σucryG_side=σucry_side1 if λy_side<1 else σucryG_side2
ηuyG_side=σG_yy/σucryG_side
σucrzG_side=σucrzG_side1 if λτ_side<1 else σucrz_side2
ηuzG_side=abs(τ_G)/σucrzG_side
σeucrG_side=σeucr_side1 if λe_side<1 else σeucrG_side2
ηueG_side=σ_e1/σeucrG_side


# Buckling resistance stress in longitudinal direction
λ_p=0.525*x4*sqrt(f_G/E_G)
Cx=(λ_p-0.22)/λ_p**2 if λ_p>0.673 else 1.0
if(λ_p>0.673):
    print("The value for slendrness grater than equal to (0.673)",Cx)
else:
    print("The value is",1)

σxrd=Cx*f_G/ϒ_M


# Buckling resistance stress in Transverse direction

λ_c=1.1*x4*sqrt(f_G/E_G)
µ=0.21*(λ_c-0.2)
k1=1 # if(l_c<=0.2): print("the value of k",k) 
k2=1/(2*λ_c**2)*((1+µ+λ_c**2)-sqrt((1+µ+λ_c**2)**2-4*λ_c**2))
k3=1/(2*λ_c**2)+0.07
p_Sd_pa=101325+1025*D_G*x9
p_Sd_ksi=p_Sd_pa*x10*x11
x12= 2*(x3**2)*f_G       #x7=2*(t_G/s_G)^2*f_y
#IF(0.05*G43-0.75<0,0,0.05*G43-0.75)
h_α1=0.05*x4-0.75
h_α2=max(0.0, h_α1)
if(h_α1<0):
    print(" The value of h_α1 is",0)
else:
    print(" The value of h_α is",h_α2)
Kp1=1
Kp2=1-h_α2*((p_Sd_ksi/f_G)-2*x3**2)
Kp=Kp1 if p_Sd_ksi<=x12 else Kp2
if Kp <= 0:
    raise ValueError("depth leaves no transverse resistance")
print(" The value of Kp is",Kp)

σy_R=(1.3*t_G/l_G*sqrt(E_G/f_G)+k4_G*(1-1.3*t_G/l_G*sqrt(E_G/f_G)))*f_G*Kp
σy_rd=σy_R/ϒ_M


# Buckling resistance stress in Shear direction
kl_1=5.34+4*(x1)**2
kl_2=5.34*x1**2+4
if(x1<1):
    print("The value of kl_1 is",kl_1)               # Please,kindly check this condition whether it is satifying this coditions.
else:
    print("The value of kl_2  is",kl_2)

λ_w=0.795*x4*sqrt(f_G/(E_G*(kl_1 if x1<1 else kl_2)))



C_τ, C_τe = shear_factors(λ_w)
print("The value of C_τ is", C_τ)

τ_rd=C_τ/ϒ_M*f_G/sqrt(3)



# Buckling resistance stress in Bi-axial with Shear direction


ci_2=(1-s_G/(120*t_G))
if(x4>120):
    print("The value of ci_1",ci_1)
else:
    print("The value of ci_2",ci_2)

print("The value of C_τe is", C_τe)
τrd=C_τe/ϒ_M*f_G/sqrt(3)


σG_xrd=σxrd   #25
σG_yrd=σy_rd
τ_rdG=τ_rd
x15=(σG_xx/σG_xrd)**2+(σG_yy/σG_yrd)**2-(ci_1 if x4>120 else ci_2)*(σG_xx/σG_xrd)*(σG_yy/σG_yrd)+(τ_G/τrd)**2
     



# DNV-RP-C201 Usage factor

LongitudinalG=σG_xx/σxrd
TransverseG=σG_yy/σy_rd
ShearG=abs(τ_G)/τ_rd
BiaxialG=sqrt(x15)














    


    











