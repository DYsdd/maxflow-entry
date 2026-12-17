import os


def solve_bytes(data: bytes) -> bytes:
    it = map(int, data.split())
    out = []
    out_app = out.append

    while True:
        n = next(it, None)
        if n is None:
            break
        m = next(it)
        if m == 0:
            out_app("0")
            continue

        sink = n - 1
        adj = [[] for _ in range(n)]
        in_e = [[] for _ in range(n)]
        m2 = 2 * m
        to = [0] * m2
        cap = [-1] * m2

        for ec, u, v, c in zip(range(0, m2, 2), it, it, it):
            if c and v and u != v and u != sink:
                adj[u].append(ec)
                to[ec] = v
                cap[ec] = c
                ec1 = ec + 1
                in_e[v].append(ec1)
                to[ec1] = u

        if not (adj[0] and in_e[sink]):
            out_app("0")
            continue

        # Initial layer-by-layer reverse BFS from sink using incoming edges only
        height = [n] * n
        height[sink] = 0
        height[0] = -1
        count = [0] * (n + 1)
        count[0] = 1
        level = [sink]
        h = 1
        while level:
            nxt_level = []
            nxt_app = nxt_level.append
            for u in level:
                for e in in_e[u]:
                    v = to[e]
                    if height[v] == n:
                        height[v] = h
                        nxt_app(v)
            if nxt_level:
                count[h] = len(nxt_level)
                h += 1
            level = nxt_level
        max_h = h - 1
        height[0] = n

        excess = [0] * n
        in_q = [False] * n
        in_q[0] = True
        in_q[sink] = True
        active = []
        act_app = active.append

        for e in adj[0]:
            v = to[e]
            if height[v] < n:
                c = cap[e]
                cap[e] = 0
                if not in_q[v]:
                    in_q[v] = True
                    act_app(v)
                excess[v] += c

        ptr = [0] * n
        work = 0
        work_limit = 16 * n + m2

        while active:
            act_app = active.append
            rebuilt = False
            for u in active:
                in_q[u] = False
                hu = height[u]
                if hu >= n:
                    continue
                ex = excess[u]
                if not ex:
                    continue
                au = adj[u]
                lau = len(au)
                p = ptr[u]
                th = hu - 1
                while ex:
                    while p < lau:
                        e = au[p]
                        v = to[e]
                        if height[v] == th:
                            ce = cap[e]
                            if ce:
                                rev = e ^ 1
                                if ex < ce:
                                    cap[e] = ce - ex
                                    cr = cap[rev]
                                    if cr < 0:
                                        cap[rev] = ex
                                        adj[v].append(rev)
                                    else:
                                        cap[rev] = cr + ex
                                    if not in_q[v]:
                                        in_q[v] = True
                                        act_app(v)
                                    excess[v] += ex
                                    ptr[u] = p
                                    excess[u] = 0
                                    ex = 0
                                    break
                                cap[e] = 0
                                cr = cap[rev]
                                if cr < 0:
                                    cap[rev] = ce
                                    adj[v].append(rev)
                                else:
                                    cap[rev] = cr + ce
                                ex -= ce
                                if not in_q[v]:
                                    in_q[v] = True
                                    act_app(v)
                                excess[v] += ce
                                if not ex:
                                    ptr[u] = p + 1
                                    excess[u] = 0
                                    break
                        p += 1
                    else:
                        count[hu] -= 1
                        if count[hu] == 0:
                            if hu < max_h:
                                for v in range(1, sink):
                                    hv = height[v]
                                    if hu < hv < n:
                                        count[hv] -= 1
                                        height[v] = n
                            max_h = hu - 1
                            height[u] = n
                            excess[u] = ex
                            break
                        min_h = n - 1
                        best_p = lau
                        ip = 0
                        for ee in au:
                            if cap[ee]:
                                hv = height[to[ee]]
                                if hv < min_h:
                                    min_h = hv
                                    best_p = ip
                                    if hv == hu:
                                        break
                            ip += 1
                        min_h += 1
                        height[u] = min_h
                        hu = min_h
                        th = min_h - 1
                        p = best_p
                        work += lau + 12
                        if min_h >= n:
                            excess[u] = ex
                            ptr[u] = p
                            break
                        count[min_h] += 1
                        if min_h > max_h:
                            max_h = min_h
                        if work >= work_limit:
                            excess[u] = ex
                            ptr[u] = p
                            work = 0
                            height = [n] * n
                            height[sink] = 0
                            height[0] = -1
                            count = [0] * (n + 1)
                            count[0] = 1
                            ptr = [0] * n
                            in_q = [False] * n
                            in_q[0] = True
                            in_q[sink] = True
                            new_active = []
                            nact_app = new_active.append
                            level = [sink]
                            h = 1
                            while level:
                                nxt_level = []
                                nxt_app = nxt_level.append
                                for qu in level:
                                    for qe in in_e[qu]:
                                        if cap[qe ^ 1] > 0:
                                            qv = to[qe]
                                            if height[qv] == n:
                                                height[qv] = h
                                                if excess[qv]:
                                                    in_q[qv] = True
                                                    nact_app(qv)
                                                nxt_app(qv)
                                    for qe in adj[qu]:
                                        if cap[qe ^ 1] > 0:
                                            qv = to[qe]
                                            if height[qv] == n:
                                                height[qv] = h
                                                if excess[qv]:
                                                    in_q[qv] = True
                                                    nact_app(qv)
                                                nxt_app(qv)
                                if nxt_level:
                                    count[h] = len(nxt_level)
                                    h += 1
                                level = nxt_level
                            max_h = h - 1
                            height[0] = n
                            active = new_active
                            rebuilt = True
                            break
                if rebuilt:
                    break
            if not rebuilt:
                break

        out_app(str(excess[sink]))

    return ("\n".join(out) + "\n").encode("ascii") if out else b""


def main() -> None:
    in_dir = os.environ.get("MAKEFUN_INPUT_DIR") or "/input"
    out_dir = os.environ.get("MAKEFUN_OUTPUT_DIR") or "/output"
    os.makedirs(out_dir, exist_ok=True)
    for name in os.listdir(in_dir):
        if name.endswith(".in"):
            with open(os.path.join(in_dir, name), "rb") as f:
                data = f.read()
            res = solve_bytes(data)
            with open(os.path.join(out_dir, name[:-3] + ".out"), "wb") as f:
                f.write(res)


if __name__ == "__main__":
    main()
