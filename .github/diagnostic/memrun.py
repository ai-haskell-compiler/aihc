#!/usr/bin/env python3
"""memrun.py OUT CMD...: samples each 0.25 s the PSS-free RSS sum of the command's
process tree and MemAvailable. Kills the tree if MemAvailable < 700 MB (reported)."""
import os,sys,time,subprocess,signal
out=sys.argv[1]; p=subprocess.Popen(sys.argv[2:],start_new_session=True)
def avail():
    for l in open('/proc/meminfo'):
        if l.startswith('MemAvailable'): return int(l.split()[1])//1024
def tree(root):
    kids={};info={}
    for d in os.listdir('/proc'):
        if d.isdigit():
            try:
                s=open(f'/proc/{d}/stat').read(); r=s.rindex(')'); f=s[r+2:].split()
                kids.setdefault(int(f[1]),[]).append(int(d)); info[int(d)]=(s[s.index('(')+1:r],int(f[21])*4096//2**20)
            except (OSError,ValueError): pass
    res=[];st=[root]
    while st:
        x=st.pop()
        if x in info: res.append((x,)+info[x])
        st+=kids.get(x,[])
    return res
t0=time.time(); a0=avail(); peak=(0,);peakmain=(0,);low=a0;killed=False;snaps=0;SNAP=[7000,10000]
with open(out,'w') as f:
    while p.poll() is None:
        t=tree(p.pid); tot=sum(x[2] for x in t); a=avail(); low=min(low,a); now=round(time.time()-t0,1)
        t.sort(key=lambda x:-x[2]); f.write(f"{now}\t{tot}\t{a}\t{' '.join(f'{x[1]}:{x[2]}' for x in t[:5])}\n"); f.flush()
        if tot>peak[0]: peak=(tot,now,[x[1:] for x in t[:6]])
        if snaps<len(SNAP) and tot>SNAP[snaps]:
            big=t[0][0]
            subprocess.run(f"(cat /proc/{big}/smaps_rollup; cat /proc/{big}/smaps | grep -E '^[0-9a-f]+-|^Rss' ) > {out}.smaps{snaps}; sudo timeout 60 gdb -p {big} -batch -ex 'set pagination off' -ex 'thread apply all bt 40' > {out}.gdb{snaps} 2>&1",shell=True)
            snaps+=1
        if a<2500: killed=True; os.killpg(p.pid,signal.SIGKILL); break
        time.sleep(0.25)
rc=p.wait()
print(f"rc={rc} time={time.time()-t0:.0f}s peak_tree_MB={peak} avail_start={a0} avail_min={low} killed_low_memory={killed}")
