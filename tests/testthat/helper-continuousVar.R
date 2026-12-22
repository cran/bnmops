
# variable1: parents 'V3' and 'V4'. 1 continuous parent (0,5) and 1 discrete parent ('yes','no')
# variable2: parents 'V1', 'V2' and 'V3'. 1 continuous parent (0,5) and 2 discrete parents ('yes','no') and ('a','b')
# variable3: parents 'V1' and 'V5'. 2 continuous parents (0,5) and (1,3)


# mopPieces
mopPiece21 <- mopPiece$new(dom=c(0,10),coef=c(5,2,1))
mopPiece22 <- mopPiece$new(dom=c(0,1),coef=c(2,0))
mopPiece23 <- mopPiece$new(dom=c(1,10),coef=c(1,0,1))
mopPiece24 <- mopPiece$new(dom=c(0,10),coef=c(4))
mopPiece25 <- mopPiece$new(dom=c(0,3),coef=c(1))
mopPiece26 <- mopPiece$new(dom=c(3,5),coef=c(1,3))
mopPiece27 <- mopPiece$new(dom=c(5,10),coef=c(2))
mopPiece28 <- mopPiece$new(dom=c(0,10),coef=c(2,1,2,1))
mopPiece29 <- mopPiece$new(dom=c(0,10),coef=c(3,1))
mopPiece210 <- mopPiece$new(dom=c(0,10),coef=c(2))
mopPiece211 <- mopPiece$new(dom=c(0,8),coef=c(3,3))
mopPiece212 <- mopPiece$new(dom=c(8,10),coef=c(2))
mopPiece213 <- mopPiece$new(dom=c(0,4),coef=c(1))
mopPiece214 <- mopPiece$new(dom=c(4,10),coef=c(1,2,1))
mopPiece215 <- mopPiece$new(dom=c(0,10),coef=c(0,0,1))
mopPiece216 <- mopPiece$new(dom=c(0,10),coef=c(5,2,1))
mopPiece217 <- mopPiece$new(dom=c(0,7),coef=c(0,1))
mopPiece218 <- mopPiece$new(dom=c(7,10),coef=c(3))

mopPiece411 <- mopPiece$new(dom=c(5,10),coef=c(1,1))
mopPiece412 <- mopPiece$new(dom=c(10,12),coef=c(2,1))
mopPiece413 <- mopPiece$new(dom=c(12,20),coef=c(3,1,1))


# mops for variable1
mop11 <- mop$new(list(mopPiece21),parents=c('V3','V4'),stateParents=list(c(0,3),'yes'))
mop12 <- mop$new(list(mopPiece22,mopPiece23),parents=c('V3','V4'),stateParents=list(c(0,3),'no'))
mop13 <- mop$new(list(mopPiece24),parents=c('V3','V4'),stateParents=list(c(3,4),'yes'))
mop14 <- mop$new(list(mopPiece25,mopPiece26,mopPiece27),parents=c('V3','V4'),stateParents=list(c(3,4),'no'))
mop15 <- mop$new(list(mopPiece28),parents=c('V3','V4'),stateParents=list(c(4,5),'yes'))
mop16 <- mop$new(list(mopPiece29),parents=c('V3','V4'),stateParents=list(c(4,5),'no'))

# mops for variable2
mop21 <- mop$new(list(mopPiece21),parents=c('V1','V2','V3'),stateParents=list(c(0,2),'yes','a'))
mop22 <- mop$new(list(mopPiece22,mopPiece23),parents=c('V1','V2','V3'),stateParents=list(c(0,2),'yes','b'))
mop23 <- mop$new(list(mopPiece24),parents=c('V1','V2','V3'),stateParents=list(c(0,2),'yes','c'))
mop24 <- mop$new(list(mopPiece25,mopPiece26,mopPiece27),parents=c('V1','V2','V3'),stateParents=list(c(0,2),'no','a'))
mop25 <- mop$new(list(mopPiece28),parents=c('V1','V2','V3'),stateParents=list(c(0,2),'no','b'))
mop26 <- mop$new(list(mopPiece29),parents=c('V1','V2','V3'),stateParents=list(c(0,2),'no','c'))
mop27 <- mop$new(list(mopPiece210),parents=c('V1','V2','V3'),stateParents=list(c(2,5),'yes','a'))
mop28 <- mop$new(list(mopPiece211,mopPiece212),parents=c('V1','V2','V3'),stateParents=list(c(2,5),'yes','b'))
mop29 <- mop$new(list(mopPiece213,mopPiece214),parents=c('V1','V2','V3'),stateParents=list(c(2,5),'yes','c'))
mop210 <- mop$new(list(mopPiece215),parents=c('V1','V2','V3'),stateParents=list(c(2,5),'no','a'))
mop211 <- mop$new(list(mopPiece216),parents=c('V1','V2','V3'),stateParents=list(c(2,5),'no','b'))
mop212 <- mop$new(list(mopPiece217,mopPiece218),parents=c('V1','V2','V3'),stateParents=list(c(2,5),'no','c'))

# mops for variable3
mop31 <- mop$new(list(mopPiece21),parents=c('V1','V5'),stateParents=list(c(0,1),c(1,2)))
mop32 <- mop$new(list(mopPiece24),parents=c('V1','V5'),stateParents=list(c(0,1),c(2,3)))
mop33 <- mop$new(list(mopPiece25,mopPiece26,mopPiece27),parents=c('V1','V5'),stateParents=list(c(1,2),c(1,2)))
mop34 <- mop$new(list(mopPiece28),parents=c('V1','V5'),stateParents=list(c(1,2),c(2,3)))
mop35 <- mop$new(list(mopPiece210),parents=c('V1','V5'),stateParents=list(c(2,3),c(1,2)))
mop36 <- mop$new(list(mopPiece211,mopPiece212),parents=c('V1','V5'),stateParents=list(c(2,3),c(2,3)))
mop37 <- mop$new(list(mopPiece216),parents=c('V1','V5'),stateParents=list(c(3,5),c(1,2)))
mop38 <- mop$new(list(mopPiece217,mopPiece218),parents=c('V1','V5'),stateParents=list(c(3,5),c(2,3)))

# mops for variable3
mop41 <- mop$new(list(mopPiece411,mopPiece412,mopPiece413))



# list of mops for each variable
mopsVar1 <- list(mop11,mop12,mop13,mop14,mop15,mop16)
mopsVar2 <- list(mop21,mop22,mop23,mop24,mop25,mop26,mop27,mop28,mop29,mop210,mop211,mop212)
mopsVar3 <- list(mop31,mop32,mop33,mop34,mop35,mop36,mop37,mop38)
mopsVar4 <- list(mop41)



# VALID VARIABLES
contVar0 <- continuousVar$new()
contVar1 <- continuousVar$new(mop=mopsVar1,parents=c('V3','V4'),parentsType=c('C','D'),children=c('V5'))
contVar2 <- continuousVar$new(mop=mopsVar2,parents=c('V1','V2','V3'),parentsType=c('C','D','D'),children=c('V5'))
contVar3 <- continuousVar$new(mop=mopsVar3,parents=c('V1','V5'),parentsType=c('C','C'),children=c('V6'))
contVar4 <- continuousVar$new(mop=mopsVar4,children=c('V1','V4'))
contVar5 <- continuousVar$new(data=c(rep(7,5),1,2,rep(15,10),10:13,3:6,rep(6,6),16,17,2,14),dataMin=0,dataMax=20)




# create mopPiece V2 / V1
mopPiece211 <- mopPiece$new(dom=c(13.75,15.75),coef=c(0.0005))
mopPiece212 <- mopPiece$new(dom=c(15.75,71.58),coef=c(-0.4166107,0.06505968,-0.003365657,7.987474e-05,-8.966452e-07,3.860922e-09))
mopPiece213 <- mopPiece$new(dom=c(71.58,80.25),coef=c(0.0001153403))

mopPiece214 <- mopPiece$new(dom=c(13.75,80.25),coef=c(-0.2311157,0.03077446,-0.001275959,2.388377e-05,-2.112757e-07,7.206443e-10))
#mopPiece215 <- mopPiece$new(dom=c(78.6424,80.25),coef=c(0.001329156))


# create mopPiece V7 / V4
mopPiece741 <- mopPiece$new(dom=c(0,11.37693),coef=c(0.6212197,-0.389867,0.09550775,-1.115972e-02,6.593801e-04,-1.899387e-05,2.117557e-07))
mopPiece742 <- mopPiece$new(dom=c(11.37693,28.5),coef=c(0.0003858949))

mopPiece743 <- mopPiece$new(dom=c(0,19.47016),coef=c(0.669865,-0.5348382,0.189861,-0.03554071,3.726599e-03,-2.196489e-04,6.792587e-06,-8.571080e-08))
mopPiece744 <- mopPiece$new(dom=c(19.47016,28.5),coef=c(0.000405967))

mopPiece745 <- mopPiece$new(dom=c(0,10),coef=c(0.156205966,-0.033783520,0.003378352))
mopPiece746 <- mopPiece$new(dom=c(10,28.5),coef=c(5.400005e-05))



# create mopPiece V3 / V6
mopPiece361 <- mopPiece$new(dom=c(0,24.71797),coef=c(0.1765993,-0.0307508,1.911456e-03,-3.869383e-05))
mopPiece362 <- mopPiece$new(dom=c(24.71797,28),coef=c(0.005345433))

mopPiece363 <- mopPiece$new(dom=c(0,0.5),coef=c(0.001996008))
mopPiece364 <- mopPiece$new(dom=c(0.5,13),coef=c(0.119099951,-0.005816242))
mopPiece365 <- mopPiece$new(dom=c(13,28),coef=c(6.65336e-05))

mopPiece366 <- mopPiece$new(dom=c(0,0.165),coef=c(0.006054552))
mopPiece367 <- mopPiece$new(dom=c(0.165,6.503067),coef=c(0.229348885,0.012999492,-0.015006526,0.001166264))
mopPiece368 <- mopPiece$new(dom=c(6.503067,28),coef=c(0.005812714))

mopPiece369 <- mopPiece$new(dom=c(0,18.62395),coef=c(0.2681245,-0.08572347,0.01213413,-8.258414e-04,2.618429e-05,-3.105270e-07))
mopPiece3610 <- mopPiece$new(dom=c(18.62395,28),coef=c(0.001045634))

mopPiece3611 <- mopPiece$new(dom=c(0,21),coef=c(0.1645735,-0.03721776,0.02206666,-6.975251e-03,9.830004e-04,-6.873269e-05,2.351670e-06,-3.146414e-08))
mopPiece3612 <- mopPiece$new(dom=c(21,28),coef=c(0.0001427144))

mopPiece3613 <- mopPiece$new(dom=c(0,0.165),coef=c(0.006048509))
mopPiece3614 <- mopPiece$new(dom=c(0.165,22),coef=c(0.080871319,-0.003172994))
mopPiece3615 <- mopPiece$new(dom=c(22,28),coef=c(0.000166334))

mopPiece3616 <- mopPiece$new(dom=c(0,0.04),coef=c(0.02497502))
mopPiece3617 <- mopPiece$new(dom=c(0.04,17.13725),coef=c(0.1659067,-3.823748e-03,-1.180735e-02,2.528985e-03,-2.106048e-04,7.767580e-06,-1.056992e-07))
mopPiece3618 <- mopPiece$new(dom=c(17.13725,28),coef=c(0.001999255))

mopPiece3619 <- mopPiece$new(dom=c(0,5.5),coef=c(0.0001814553))
mopPiece3620 <- mopPiece$new(dom=c(5.5,22.29),coef=c(0.0545194991,0.0003541477))
mopPiece3621 <- mopPiece$new(dom=c(22.29,28),coef=c(0.0001747818))


# create mopPiece V1 / V4, V8
mopPiece1481 <- mopPiece$new(dom=c(29,35.14216),coef=c(0.001910275))
mopPiece1482 <- mopPiece$new(dom=c(35.14216,76),coef=c(-0.2520261486,0.0099744777,-0.0000862691))
mopPiece1483 <- mopPiece$new(dom=c(76,77),coef=c(0.000999001))

mopPiece1484 <- mopPiece$new(dom=c(29,50),coef=c(4.7524e-05))
mopPiece1485 <- mopPiece$new(dom=c(50,70),coef=c(0.0006342042,0.0008210999))
mopPiece1486 <- mopPiece$new(dom=c(70,77),coef=c(0.000142572))

mopPiece1487 <- mopPiece$new(dom=c(29,35.21999),coef=c(0.001256032 ))
mopPiece1488 <- mopPiece$new(dom=c(35.21999,77),coef=c(-15.5661,1.76133,-0.08166184,0.001980131,-2.639897e-05,1.831713e-07,-5.166123e-10))
#mopPiece1489 <- mopPiece$new(dom=c(74.35794,77),coef=c(0.002954022))

mopPiece14810 <- mopPiece$new(dom=c(29,65),coef=c(10.39452,-1.18577,0.05268937,-1.139415e-03,1.202816e-05,-4.974466e-08))
mopPiece14811 <- mopPiece$new(dom=c(65,77),coef=c(8.325008e-05))

mopPiece14812 <- mopPiece$new(dom=c(29,40),coef=c(0.002232394))
mopPiece14813 <- mopPiece$new(dom=c(40,71),coef=c(-0.3313181586,0.0122427258,-0.0001002327))
mopPiece14814 <- mopPiece$new(dom=c(71,77),coef=c(0.0001665002))

mopPiece14815 <- mopPiece$new(dom=c(29,71.35416),coef=c(7.871672,-0.9920566,0.0509598,-1.370600e-03,2.044535e-05,-1.606624e-07,5.195203e-10))
mopPiece14816 <- mopPiece$new(dom=c(71.35416,77),coef=c(0.0009840082))
#mopPiece14817 <- mopPiece$new(dom=c(74.01206,77),coef=c(0.001859326))



# create mopPiece V1 / V2, V3, V7
mopPiece12671 <- mopPiece$new(dom=c(29,48),coef=c(5.252653e-05))
mopPiece12672 <- mopPiece$new(dom=c(48,69),coef=c(0.0741400898,-0.0004549759))
mopPiece12673 <- mopPiece$new(dom=c(69,77),coef=c(0.0001247505))

mopPiece12674 <- mopPiece$new(dom=c(29,43),coef=c(0.006409626))
mopPiece12675 <- mopPiece$new(dom=c(43,71),coef=c(75.06062,-5.403203,0.1444286,-1.698714e-03,7.420618e-06))
mopPiece12676 <- mopPiece$new(dom=c(71,77),coef=c(0.000166334 ))

mopPiece12677 <- mopPiece$new(dom=c(29,75.83384),coef=c(5.311279,-0.699671,0.03777213,-1.070537e-03,1.680947e-05,-1.383787e-07,4.655013e-10))
mopPiece12678 <- mopPiece$new(dom=c(75.83384,77),coef=c(0.01008842))

mopPiece12679 <- mopPiece$new(dom=c(29,41),coef=c(8.3167e-05))
mopPiece126710 <- mopPiece$new(dom=c(41,74),coef=c(0.5846721,-0.03497675,7.154654e-04,-4.736351e-06))
mopPiece126711 <- mopPiece$new(dom=c(74,77),coef=c(0.007394917))

mopPiece126712 <- mopPiece$new(dom=c(29,42),coef=c(7.676954e-05))
mopPiece126713 <- mopPiece$new(dom=c(42,68),coef=c(0.0255740096,0.0002329229))
mopPiece126714 <- mopPiece$new(dom=c(68,77),coef=c(0.0001108893 ))

mopPiece126715 <- mopPiece$new(dom=c(29,54),coef=c(3.992016e-05))
mopPiece126716 <- mopPiece$new(dom=c(54,66),coef=c(-0.113438532,0.003276759))
mopPiece126717 <- mopPiece$new(dom=c(66,77),coef=c(9.072764e-05))

mopPiece126718 <- mopPiece$new(dom=c(29,35),coef=c(0.000166334))
mopPiece126719 <- mopPiece$new(dom=c(35,70),coef=c(-0.1846074,0.008669660,-8.467707e-05))
mopPiece126720 <- mopPiece$new(dom=c(70,77),coef=c(0.000142572))

mopPiece126721 <- mopPiece$new(dom=c(29,34),coef=c(0.0001996008))
mopPiece126722 <- mopPiece$new(dom=c(34,71),coef=c(0.0041982545,0.0004338062))
mopPiece126723 <- mopPiece$new(dom=c(71,77),coef=c(0.000166334))

mopPiece126724 <- mopPiece$new(dom=c(29,77),coef=c(0.02083333))

mopPiece126725 <- mopPiece$new(dom=c(29,77),coef=c(0.02083333))

mopPiece126726 <- mopPiece$new(dom=c(29,77),coef=c(0.02083333))

mopPiece126727 <- mopPiece$new(dom=c(29,55),coef=c(3.838477e-05))
mopPiece126728 <- mopPiece$new(dom=c(55,76),coef=c(0.216389954,-0.002578106))
mopPiece126729 <- mopPiece$new(dom=c(76,77),coef=c(0.000998004))



# create mopPiece V4 / V5, V6
mopPiece4561 <- mopPiece$new(dom=c(94,191.7499),coef=c(8.715842,-0.3324865,4.952778e-03,-3.600636e-05,1.280149e-07,-1.785173e-10))
mopPiece4562 <- mopPiece$new(dom=c(191.7499,200),coef=c(0.0004907306))

mopPiece4563 <- mopPiece$new(dom=c(94,115),coef=c(4.7524e-05))
mopPiece4564 <- mopPiece$new(dom=c(115,160),coef=c(0.0469923080,-0.0001804687))
mopPiece4565 <- mopPiece$new(dom=c(160,200),coef=c(2.49501e-05))

mopPiece4566 <- mopPiece$new(dom=c(94,101),coef=c(0.0001427144))
mopPiece4567 <- mopPiece$new(dom=c(101,200),coef=c(71.00254,-2.936136,0.04991269,-4.467140e-04,2.221967e-06,-5.829188e-09,6.306668e-12))

mopPiece4568 <- mopPiece$new(dom=c(94,200),coef=c(0.009433962))






# TMOPS TO TEST learn1DiscrParent
# dataAustralian V2 and V1 defined in [13.75,80.25]
tmopAustralian21a <- tmop$new(mopPiece=list(mopPiece211,mopPiece212,mopPiece213),parents='V1',stateParents=list(c('0')))
#tmopAustralian21b <- tmop$new(mopPiece=list(mopPiece214,mopPiece215),parents='V1',stateParents=list(c('1')))
tmopAustralian21b <- tmop$new(mopPiece=list(mopPiece214),parents='V1',stateParents=list(c('1')))

# dataAustralian V7 and V4 defined in [0,28.5]
tmopAustralian74a <- tmop$new(mopPiece=list(mopPiece741,mopPiece742),parents='V4',stateParents=list(c('1')))
tmopAustralian74b <- tmop$new(mopPiece=list(mopPiece743,mopPiece744),parents='V4',stateParents=list(c('2')))
tmopAustralian74c <- tmop$new(mopPiece=list(mopPiece745,mopPiece746),parents='V4',stateParents=list(c('3')))

# dataAustralian V3 and V6 defined in [0,28]
tmopAustralian36a <- tmop$new(mopPiece=list(mopPiece361,mopPiece362),parents='V6',stateParents=list(c('1')))
tmopAustralian36b <- tmop$new(mopPiece=list(mopPiece363,mopPiece364,mopPiece365),parents='V6',stateParents=list(c('2')))
tmopAustralian36c <- tmop$new(mopPiece=list(mopPiece366,mopPiece367,mopPiece368),parents='V6',stateParents=list(c('3')))
tmopAustralian36d <- tmop$new(mopPiece=list(mopPiece369,mopPiece3610),parents='V6',stateParents=list(c('4')))
tmopAustralian36e <- tmop$new(mopPiece=list(mopPiece3611,mopPiece3612),parents='V6',stateParents=list(c('5')))
tmopAustralian36f <- tmop$new(mopPiece=list(mopPiece3613,mopPiece3614,mopPiece3615),parents='V6',stateParents=list(c('7')))
tmopAustralian36g <- tmop$new(mopPiece=list(mopPiece3616,mopPiece3617,mopPiece3618),parents='V6',stateParents=list(c('8')))
tmopAustralian36h <- tmop$new(mopPiece=list(mopPiece3619,mopPiece3620,mopPiece3621),parents='V6',stateParents=list(c('9')))




# TMOPS TO TEST learnContinuousParents
# dataCleveland V1 / V4, V8 defined in [29,77]
tmopCleveland148a <- tmop$new(mopPiece=list(mopPiece1481,mopPiece1482,mopPiece1483),parents=c('V4','V8'),stateParents=list(c(94,147),c(71,136.5)))
tmopCleveland148b <- tmop$new(mopPiece=list(mopPiece1484,mopPiece1485,mopPiece1486),parents=c('V4','V8'),stateParents=list(c(147,200),c(71,136.5)))
#tmopCleveland148c <- tmop$new(mopPiece=list(mopPiece1487,mopPiece1488,mopPiece1489),parents=c('V4','V8'),stateParents=list(c(94,147),c(136.5,169.25)))
tmopCleveland148c <- tmop$new(mopPiece=list(mopPiece1487,mopPiece1488),parents=c('V4','V8'),stateParents=list(c(94,147),c(136.5,169.25)))
tmopCleveland148d <- tmop$new(mopPiece=list(mopPiece14810,mopPiece14811),parents=c('V4','V8'),stateParents=list(c(94,147),c(169.25,202)))
tmopCleveland148e <- tmop$new(mopPiece=list(mopPiece14812,mopPiece14813,mopPiece14814),parents=c('V4','V8'),stateParents=list(c(147,200),c(136.5,202)))
#tmopCleveland148f <- tmop$new(mopPiece=list(mopPiece14815,mopPiece14816,mopPiece14817),parents=c('V4','V8'),stateParents=list(c(94,147),c(136.5,202)))
tmopCleveland148f <- tmop$new(mopPiece=list(mopPiece14815,mopPiece14816),parents=c('V4','V8'),stateParents=list(c(94,147),c(136.5,202)))


# TMOPS TO TEST learn with discrete parents
# dataCleveland V1 / V2, V6, V7 defined in [29,77]
tmopCleveland1267a <- tmop$new(mopPiece=list(mopPiece126721,mopPiece126722,mopPiece126723),parents=c('V2','V6','V7'),stateParents=list(0,0,0))
tmopCleveland1267b <- tmop$new(mopPiece=list(mopPiece126718,mopPiece126719,mopPiece126720),parents=c('V2','V6','V7'),stateParents=list(1,0,0))
tmopCleveland1267c <- tmop$new(mopPiece=list(mopPiece126715,mopPiece126716,mopPiece126717),parents=c('V2','V6','V7'),stateParents=list(0,1,0))
tmopCleveland1267d <- tmop$new(mopPiece=list(mopPiece126712,mopPiece126713,mopPiece126714),parents=c('V2','V6','V7'),stateParents=list(1,1,0))
tmopCleveland1267e <- tmop$new(mopPiece=list(mopPiece126727,mopPiece126728,mopPiece126729),parents=c('V2','V6','V7'),stateParents=list(0,0,1))
tmopCleveland1267f <- tmop$new(mopPiece=list(mopPiece126726),parents=c('V2','V6','V7'),stateParents=list(1,0,1))
tmopCleveland1267g <- tmop$new(mopPiece=list(mopPiece126725),parents=c('V2','V6','V7'),stateParents=list(0,1,1))
tmopCleveland1267h <- tmop$new(mopPiece=list(mopPiece126724),parents=c('V2','V6','V7'),stateParents=list(1,1,1))
tmopCleveland1267i <- tmop$new(mopPiece=list(mopPiece12679,mopPiece126710,mopPiece126711),parents=c('V2','V6','V7'),stateParents=list(0,0,2))
tmopCleveland1267j <- tmop$new(mopPiece=list(mopPiece12677,mopPiece12678),parents=c('V2','V6','V7'),stateParents=list(1,0,2))
tmopCleveland1267k <- tmop$new(mopPiece=list(mopPiece12674,mopPiece12675,mopPiece12676),parents=c('V2','V6','V7'),stateParents=list(0,1,2))
tmopCleveland1267l <- tmop$new(mopPiece=list(mopPiece12671,mopPiece12672,mopPiece12673),parents=c('V2','V6','V7'),stateParents=list(1,1,2))




# TMOPS TO TEST learn with mixed parents
# dataCleveland V4 / V5, V6 defined in [94,200]
tmopCleveland456a <- tmop$new(mopPiece=list(mopPiece4561,mopPiece4562),parents=c('V5','V6'),stateParents=list(c(126,345),0))
tmopCleveland456b <- tmop$new(mopPiece=list(mopPiece4563,mopPiece4564,mopPiece4565),parents=c('V5','V6'),stateParents=list(c(345,564),0))
tmopCleveland456c <- tmop$new(mopPiece=list(mopPiece4566,mopPiece4567),parents=c('V5','V6'),stateParents=list(c(126,345),1))
tmopCleveland456d <- tmop$new(mopPiece=list(mopPiece4568),parents=c('V5','V6'),stateParents=list(c(345,564),1))










