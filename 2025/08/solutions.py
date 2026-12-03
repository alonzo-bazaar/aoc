# I'm tired
# it's late
# I'm sorry

points = None
with open('toyinput') as f:
    points = [[int(j) for j in i.strip().split(',')] for i in f.readlines()]

def two_closest(ps:List[List[int]]) ->
