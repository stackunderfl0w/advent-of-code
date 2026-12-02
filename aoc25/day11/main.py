

import networkx as nx

def bfs(current, target ,nodes, cache):
    if current in cache:
        return cache[current]
    if current=="out" and target!= "out":
        return 0
    if current==target:
        return 1
    cur_node=nodes.get(current)


    if cur_node==None:
        print(f"Node not found {current}")
        exit(-1)

    found = sum ([(bfs(x,target,nodes,cache)) for x in cur_node])

    cache[current]=found

    return (found)

def find_node(name,nodes):
    for n in nodes:
        if n[0]==name:
            return n
    return None


# def bfs2(path,nodes):
#   if(len(path)>1000):
#       print (eek)
#   if path[-1]=="out":
#       if "fft" in path and "dac" in path:
#           print(path)
#           return 1
#       return 0
#   cur_node=nodes.get(path[-1])

#   if cur_node==None:
#       print(f"Node not found {path[-1]} from path {path}")
#       exit(-1)

#   return (sum ([(bfs2(path+[x],nodes)) for x in cur_node]))




def solve_file(filename):
    nodes = {}

    with open(filename, "r", newline="") as f:
        for line in f:
            line = line.strip()
            if not line:
                continue  # skip blank lines

            name=line[0:3]
            connections = line[4:].split( )
            # nodes.append((name,connections))
            nodes[name]=connections

    # for n in nodes:
    #   print (n)
    if filename != "input_example2":
        print(bfs("you","out",nodes,{}))

    if filename != "input_example":
        # print(bfs2(["svr"],nodes))


        svr_fft=bfs("svr","fft",nodes,{})
        fft_dac=bfs("fft","dac",nodes,{})
        dac_out=bfs("dac","out",nodes,{})


        print(f"svr_fft {svr_fft}")
        print(f"fft_dac {fft_dac}")
        print(f"dac_out {dac_out}")
        print(svr_fft*fft_dac*dac_out)

        svr_dac=bfs("svr","dac",nodes,{})
        dac_fft=bfs("dac","fft",nodes,{})
        fft_out=bfs("fft","out",nodes,{})


        print(f"svr_dac {svr_dac}")
        print(f"dac_fft {dac_fft}")
        print(f"fft_out {fft_out}")
        print(svr_dac*dac_fft*fft_out)



if __name__ == "__main__":
    results = solve_file("input_example")
    results = solve_file("input_example2")
    results = solve_file("input")

