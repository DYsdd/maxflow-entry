import _json
import os


class _Ctx:
    parse_float = float
    parse_int = int
    parse_constant = None
    strict = False
    object_hook = None
    object_pairs_hook = None


_SCAN = _json.make_scanner(_Ctx())
_TRANS = bytes.maketrans(b" \n", b",,")
_EVEN = tuple(range(0, 4000, 2))
_ODD = tuple(range(1, 4000, 2))


def solve_bytes(data: bytes) -> bytes:
    if not data:
        return b""
    try:
        nums = _SCAN("[" + data.translate(_TRANS).decode("latin1") + "0]", 0)[0]
        L = len(nums) - 1
    except Exception:
        nums = list(map(int, data.split()))
        L = len(nums)

    p = 0
    out = []
    oapp = out.append
    la = list.append
    EVEN = _EVEN
    ODD = _ODD

    while p < L:
        n = nums[p]
        m = nums[p + 1]
        p += 2
        if not m:
            oapp("0")
            continue

        q = p + 3 * m
        U = nums[p:q:3]
        V = nums[p + 1:q:3]
        C = nums[p + 2:q:3]
        p = q
        sink = n - 1
        m2 = m + m

        adj = [[] for _ in range(n)]
        any(map(la, map(adj.__getitem__, U), EVEN if m <= 2000 else range(0, m2, 2)))
        a0 = adj[0]
        if not a0:
            oapp("0")
            continue

        out0 = 0
        for e in a0:
            k = e >> 1
            if V[k]:
                out0 += C[k]
        if not out0:
            oapp("0")
            continue

        # Fast path 1: unweighted bipartite matching (all cap == 1, disjoint L -> R, skip ine)
        if C[0] == 1 and out0 <= n - 2 and max(C) == 1 and 0 not in C:
            in_L = [False] * n
            from_src = []
            fs_app = from_src.append
            ok = True
            for e in a0:
                v = V[e >> 1]
                if v == sink or v == 0 or in_L[v]:
                    ok = False
                    break
                in_L[v] = True
                fs_app(v)
            if ok:
                in_R = [False] * n
                r_cnt = 0
                for u in range(1, sink):
                    if not in_L[u]:
                        au = adj[u]
                        if len(au) == 1 and V[au[0] >> 1] == sink:
                            in_R[u] = True
                            r_cnt += 1
                        elif au:
                            ok = False
                            break
                if ok and r_cnt:
                    for u in from_src:
                        for e in adj[u]:
                            if not in_R[V[e >> 1]]:
                                ok = False
                                break
                        if not ok:
                            break
                else:
                    ok = False
            if ok:
                match_r = [-1] * n
                match_l = [-1] * n
                unmatched = []
                uapp = unmatched.append
                flow = 0
                for u in from_src:
                    for e in adj[u]:
                        v = V[e >> 1]
                        if match_r[v] < 0:
                            match_r[v] = u
                            match_l[u] = v
                            flow += 1
                            break
                    else:
                        uapp(u)
                for start in unmatched:
                    parent = [-1] * n
                    bq = [start]
                    bq_app = bq.append
                    found_r = -1
                    for u in bq:
                        for e in adj[u]:
                            v = V[e >> 1]
                            if parent[v] < 0:
                                parent[v] = u
                                mu = match_r[v]
                                if mu < 0:
                                    found_r = v
                                    break
                                bq_app(mu)
                        if found_r >= 0:
                            break
                    if found_r >= 0:
                        flow += 1
                        v = found_r
                        while True:
                            u = parent[v]
                            pv = match_l[u]
                            match_r[v] = u
                            match_l[u] = v
                            if pv < 0:
                                break
                            v = pv
                oapp(str(flow))
                continue

        # Fast path 2: dense small graph (skip ine build & init_bfs; lazy ine if global relabel triggers)
        if n <= 64 and m > (n * n >> 1):
            to = [0] * m2
            to[::2] = V
            to[1::2] = U
            cap = [-1] * m2
            cap[::2] = C
            src, dst = 0, sink
            fwd_bit = 0
            adj[dst].clear()
            ine = None
            inT = 1 << 60
            height = [1] * n
            height[dst] = 0
            height[src] = n
            count = [0] * (n + 1)
            count[0] = 1
            count[1] = n - 2
            max_h = 1
        else:
            ine = [[] for _ in range(n)]
            any(map(la, map(ine.__getitem__, V), ODD if m <= 2000 else range(1, m2, 2)))
            it_e = ine[sink]
            if not it_e:
                oapp("0")
                continue

            inT = 0
            for e in it_e:
                k = e >> 1
                if U[k] != sink:
                    inT += C[k]
            if not inT:
                oapp("0")
                continue

            to = [0] * m2
            to[::2] = V
            to[1::2] = U
            cap = [-1] * m2

            if inT < out0:
                adj, ine = ine, adj
                src, dst = sink, 0
                out0, inT = inT, out0
                cap[1::2] = C
                fwd_bit = 1
            else:
                src, dst = 0, sink
                cap[::2] = C
                fwd_bit = 0

            adj[dst].clear()
            ine[src].clear()

            height = [n] * n
            height[dst] = 0
            height[src] = -1
            count = [0] * (n + 1)
            count[0] = 1
            level = [dst]
            h = 1
            if 0 not in C:
                while level:
                    nxt_level = []
                    nxt_app = nxt_level.append
                    for qu in level:
                        for qe in ine[qu]:
                            qv = to[qe]
                            if height[qv] == n:
                                height[qv] = h
                                nxt_app(qv)
                    if nxt_level:
                        count[h] = len(nxt_level)
                        h += 1
                    level = nxt_level
            else:
                while level:
                    nxt_level = []
                    nxt_app = nxt_level.append
                    for qu in level:
                        for qe in ine[qu]:
                            if cap[qe ^ 1]:
                                qv = to[qe]
                                if height[qv] == n:
                                    height[qv] = h
                                    nxt_app(qv)
                    if nxt_level:
                        count[h] = len(nxt_level)
                        h += 1
                    level = nxt_level
            max_h = h - 1
            height[src] = n

        excess = [0] * n
        excess[dst] = 1
        active = []
        act_app = active.append
        injected = 0
        for e in adj[src]:
            c = cap[e]
            if c:
                v = to[e]
                if height[v] < n:
                    cap[e] = 0
                    if not excess[v]:
                        act_app(v)
                    excess[v] += c
                    injected += c

        cap_lim = (injected if injected < inT else inT) + 1
        if excess[dst] >= cap_lim:
            oapp(str(excess[dst] - 1))
            continue

        work = 0
        work_limit = 12 * n + m2

        while active:
            act_app = active.append
            rebuilt = False
            for u in active:
                hu = height[u]
                if hu >= n:
                    continue
                ex = excess[u]
                if not ex:
                    continue
                au = adj[u]
                th = hu - 1
                while ex:
                    for e in au:
                        if height[to[e]] == th:
                            ce = cap[e]
                            if ce:
                                v = to[e]
                                rev = e ^ 1
                                if ex < ce:
                                    cap[e] = ce - ex
                                    cr = cap[rev]
                                    if cr < 0:
                                        cap[rev] = ex
                                        adj[v].append(rev)
                                    else:
                                        cap[rev] = cr + ex
                                    if not excess[v]:
                                        act_app(v)
                                    excess[v] += ex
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
                                if not excess[v]:
                                    act_app(v)
                                excess[v] += ce
                                if not ex:
                                    excess[u] = 0
                                    break
                    else:
                        count[hu] -= 1
                        if count[hu] == 0:
                            if hu < max_h:
                                for v in range(n):
                                    hv = height[v]
                                    if hu < hv < n:
                                        count[hv] -= 1
                                        height[v] = n
                            max_h = hu - 1
                            height[u] = n
                            excess[u] = ex
                            break
                        height[u] = n
                        min_h = n - 1
                        best_e = -1
                        for ee in au:
                            if cap[ee]:
                                hv = height[to[ee]]
                                if hv < min_h:
                                    min_h = hv
                                    best_e = ee
                                    if hv == hu:
                                        break
                        min_h += 1
                        height[u] = min_h
                        hu = min_h
                        th = min_h - 1
                        if min_h >= n:
                            excess[u] = ex
                            break
                        count[min_h] += 1
                        if min_h > max_h:
                            max_h = min_h
                        work += len(au) + 12
                        if work >= work_limit:
                            if ine is None:
                                ine = [[] for _ in range(n)]
                                any(map(la, map(ine.__getitem__, V), ODD if m <= 2000 else range(1, m2, 2)))
                                ine[src].clear()
                            excess[u] = ex
                            work = 0
                            height = [n] * n
                            height[dst] = 0
                            height[src] = -1
                            count = [0] * (n + 1)
                            count[0] = 1
                            new_active = []
                            nact_app = new_active.append
                            level = [dst]
                            h = 1
                            while level:
                                nxt_level = []
                                nxt_app = nxt_level.append
                                for qu in level:
                                    for qe in ine[qu]:
                                        if cap[qe ^ 1]:
                                            qv = to[qe]
                                            if height[qv] == n:
                                                height[qv] = h
                                                if excess[qv]:
                                                    nact_app(qv)
                                                nxt_app(qv)
                                    for qe in adj[qu]:
                                        if (qe & 1) == fwd_bit and cap[qe ^ 1] > 0:
                                            qv = to[qe]
                                            if height[qv] == n:
                                                height[qv] = h
                                                if excess[qv]:
                                                    nact_app(qv)
                                                nxt_app(qv)
                                if nxt_level:
                                    count[h] = len(nxt_level)
                                    h += 1
                                level = nxt_level
                            max_h = h - 1
                            height[src] = n
                            active = new_active
                            rebuilt = True
                            break
                        # Push immediately along best_e without rescanning au
                        ce = cap[best_e]
                        v = to[best_e]
                        rev = best_e ^ 1
                        if ex < ce:
                            cap[best_e] = ce - ex
                            cr = cap[rev]
                            if cr < 0:
                                cap[rev] = ex
                                adj[v].append(rev)
                            else:
                                cap[rev] = cr + ex
                            if not excess[v]:
                                act_app(v)
                            excess[v] += ex
                            excess[u] = 0
                            ex = 0
                            break
                        cap[best_e] = 0
                        cr = cap[rev]
                        if cr < 0:
                            cap[rev] = ce
                            adj[v].append(rev)
                        else:
                            cap[rev] = cr + ce
                        ex -= ce
                        if not excess[v]:
                            act_app(v)
                        excess[v] += ce
                        if not ex:
                            excess[u] = 0
                            break
                if rebuilt:
                    break
            if not rebuilt:
                break

        oapp(str(excess[dst] - 1))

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
