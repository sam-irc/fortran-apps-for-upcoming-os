program kerbal
implicit none
real :: vol, di, rad, hei, utl, den, dry, ful, isp, egw, pyd, dv, typ, twr, vol2, stgs, di2, rad2, hei2, isp2, dv2, dvt, twr2, prop1, prop2, egw2, utl2, dry2, ful2, propm1, propm2, egt1, egt2, typ2, pyd2
print *, 'enter paylod mass'
read(*,*) pyd
print *, 'enter the isp of the engine you are using'
read (*,*) isp
print *, 'enter the isp of the 2nd engine you are using'
read (*,*) isp2
print *, 'enter the density of the first propellant kg/m^3'
read(*,*) prop1
print *, 'enter the density of the second propellant kg/m^3'
read(*,*) prop2
print *, 'enter the weight of the first engine'
read(*,*) egw
print *, 'enter the weight of the second engine'
read(*,*) egw2
print *, 'enter how much of the tank is usable (stage 1, 99% = 0.99)'
read(*,*) utl
print *, 'enter how much of the tank is usable (stage 2, 99% = 0.99)'
read(*,*) utl2
print *, 'enter first tank type ( 1 for baloon, 2 for conventional,)'
read (*,*) typ
print *, 'enter second tank type ( 1 for baloon, 2 for conventional)'
read(*,*) typ2
print *, 'enter the thrust of the first engine in newtons'
read(*,*) egt1
print *, 'enter the thrust of the second engine in newtons'
read(*,*) egt2

do while (dvt < 11000)
dvt = dv + dv2



do while (twr >= 1.01)
rad = rad + 1
hei = hei + 1
vol = 3.14159 * (rad ** 2) * hei
vol = vol * utl
vol = vol * 1000
propm1 = vol * prop1
if (typ == 1) then
dry = propm1 * 0.02
else
dry = propm1 * 0.05
end if
ful = dry + propm1 + egw + pyd
twr = (egt1 /(9.81 * ful))
end do
dv = ((isp * 9.81) * log(dry/ful))
do while (twr2 >= 10.1)
pyd2 = ful
rad2 = rad2 + 1
hei2= hei2 + 1
vol2 = 3.14159 * (rad2 ** 2) * hei2
vol2 = vol2 * utl2
vol2 = vol2 * 1000
propm2 = vol2 * prop2
if (typ2 == 1) then
dry = propm1 * 0.02
else
dry2 = propm2 * 0.05
end if
ful2 = dry2+ propm2 + egw2 + pyd2
twr2 = (egt2 /(9.81 * ful2))
end do
dv2 = ((isp2 * 9.81) * log(dry2/ful2))
end do
print *, "the radius of the second stage is", rad, "the height of the second stage is", hei, "the radius of the first stage is", rad2, "the height of the first stage is", hei2
end program
