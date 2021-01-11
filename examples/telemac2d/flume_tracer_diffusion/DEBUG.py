import matplotlib.pylab as plt
import numpy as np

def plot_segment(point1, point2, **kwargs):
    x_values = [point1[0], point2[0]]
    y_values = [point1[1], point2[1]]
    plt.plot(x_values, y_values, **kwargs)

def plot_line(coef, **kwargs):
    n = 1000
    x = np.linspace(0, 100, n)
    y = (-coef[0]*x -coef[2]) /coef[1]
    plt.plot(x, y)

DD = [   8.3333333333333481E-002 ,  0.16666666666666652      , -0.40625000000000006      ]
I =[   1.5000000000000000      ,   1.7500000000000000      ]
J =[   1.2500000000000000      ,   1.7500000000000000      ]
A =[   1.3333333333333333      ,   1.6666666666666667      ]
B =[   1.4166666666666667      ,   1.8333333333333333      ]
E =[   1.5000000000000000      ,   2.0000000000000000      ]
F =[   1.2500000000000000      ,   1.5000000000000000      ]
M =[   1.3750000000000011      ,   1.7500000000000000      ]
JP =[  -1.9583333333333333      ,  -1.4583333333333333      ]
ALPHAJ =[   12.833333333333332      ]
IP =[  -1.7916666666666667      ,  -1.5416666666666667      ]
ALPHAI =[   13.166666666666666      ]


plot_segment(I, J, color="k")
plot_segment(J, F, color="b")
plot_segment(J, E, color="b")
plot_segment(I, F, color="b")
plot_segment(I, E, color="b")
plot_segment(A, B, color="r")
plot_segment(IP, JP, color="g")

plot_line(coef=DD, color="g")

plt.plot(IP[0], IP[1], color="g", marker='x')
plt.plot(JP[0], JP[1], color="g", marker='s')
plt.plot(M[0], M[1], color="r", marker='o')

plt.show()

