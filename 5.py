from collections import deque

def seuil(n,x):
    if x <= 9999:
        return x
    return n

def voisins(n):
    vpot = [9*n, int(str(n).replace('0','5')), int(str(n).replace('1','9')), 6*n, 10*n+9, n//2, 10*n+6, int(oct(n)[2:]), n//10 ]
    return [ seuil(n,x) for x in vpot  ]


def BFS(n0, dmax):
    file = deque([n0])
    dist = {n0: 0}
    while len(file) > 0 :
        x = file.popleft()
        for v in voisins(x):
            if dist[x] > dmax-1:
                break
            if v not in dist:
                file.append(v)
                dist[v] = dist[x] + 1
    return sum(dist.keys())

print(f"Part 1: { BFS(0, 3) }")
print(f"Part 2: { BFS(0, float('inf')) }")