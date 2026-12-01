if __name__ == "__main__":
    with open("01/input.txt") as f:
        nums = [int(x.strip(" \n")) for x in f.readlines()]
        c = {}
        for n in nums:
            if n in c:
                continue
            c[n] = nums.count(n)
        so = sorted(set(nums), key=lambda n: c[n], reverse=True)
        print(so[:3], so[0] * so[1] * so[2])
        print(so[-3:], so[-1] * so[-2] * so[-3])
