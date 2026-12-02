


import itertools,re
import operator
def solve_file(filename):
    outputs = []
    lines=[]
    with open(filename, "r", newline="") as f:
        for line in f:
            line = line.strip()
            lines.append(line)

    block_sizes=[]
    puzzle_sizes=[]
    puzzle_inputs=[]

    passes=0
    fails=0

    unknown=0

    for x in range(5):
        present_lines=lines[x*5:(x+1)*5]
        print (present_lines)

        merged_list = list(itertools.chain.from_iterable(present_lines))

        print(merged_list)
        block_sizes.append(merged_list.count('#'))
        print (block_sizes[x])

    for line in(lines[30:]):
        nums = [int(x) for x in re.findall(r'\d+', line)]
        print (nums)
        print (nums[2:])


        puzzle_size=nums[0]*nums[1]
        puzzle_input_blocks=sum(map(operator.mul,block_sizes,nums[2:]))
        print(puzzle_size)
        print(puzzle_input_blocks)
        print(f"puzzle_size {puzzle_size}")
        print(f"puzzle_input_blocks {puzzle_input_blocks}")
        print(f"theomax {sum(nums[2:])*9}")

        print(sum(nums[2:]))

        if sum(nums[2:]) <= (nums[0]//3) * (nums[1]//3):
            passes += 1

        # if sum(nums[2:])*9<puzzle_size:
        #     passes+=1
        elif(puzzle_input_blocks>puzzle_size):
            fails+=1
        else:
            unknown+=1
            # exit()
    print(f"passes {passes}")
    print(f"fails {fails}")
    print(f"unknown {unknown}")




if __name__ == "__main__":
    results = solve_file("input")