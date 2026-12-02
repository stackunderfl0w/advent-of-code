from shapely.geometry import Polygon, box

import itertools

# polygon
poly = Polygon([(0,0), (5,0), (6,3), (3,6), (0,5)])

# rectangle (xmin, ymin, xmax, ymax)
rect = box(1, 1, 3, 3)

# tests
contained = rect.within(poly)
print("Rectangle inside polygon?", contained)


import csv

data_as_ints = []
# with open('input_example', 'r', newline='') as csvfile:
with open('input', 'r', newline='') as csvfile:
    reader = csv.reader(csvfile)
    for row in reader:
        # Convert each string in the row to an integer
        int_row = tuple([int(item) for item in row])
        data_as_ints.append(int_row)

print(data_as_ints)
print(data_as_ints[0])

# edges = list(zip(data_as_ints, data_as_ints[1:] + [data_as_ints[0]]))
# print(edges)


poly=Polygon(data_as_ints)

rect = box(11, 7, 10, 6)

contained = rect.within(poly)

print(contained)

pairs=list(itertools.product(data_as_ints, data_as_ints))


areas=list(map(lambda x: (abs (x[1][0]-x[0][0])+1) *(abs(x[1][1]-x[0][1])+1), pairs))

print (max (areas))

pairs=list(filter(lambda item: box(item[0][0],item[0][1],item[1][0],item[1][1]).within(poly), pairs))

areas=list(map(lambda x: (abs (x[1][0]-x[0][0])+1) *(abs(x[1][1]-x[0][1])+1), pairs))

print (max (areas))

