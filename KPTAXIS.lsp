;; KPTAXIS 4 | AutoCAD для Windows
;; Загрузите этот файл через _APPLOAD, введите KPTAXIS и выберите блок.
;; Для нескольких контуров встроенный исходный код C# собирается локально
;; компилятором .NET Framework 4. Интернет и отдельный установщик не нужны.
(defun ka:+ (a b) (mapcar '+ a b))
(defun ka:- (a b) (mapcar '- a b))
(defun ka:* (a s) (mapcar '(lambda (x) (* x s)) a))
(defun ka:mid (a b) (ka:* (ka:+ a b) 0.5))
(defun ka:dot (a b) (apply '+ (mapcar '* a b)))
(defun ka:n (v) (list (- (cadr v)) (car v)))
(defun ka:unit (v) (ka:* v (/ 1.0 (distance '(0.0 0.0) v))))
(defun ka:proj (p a u) (ka:+ a (ka:* u (ka:dot u (ka:- p a)))))
(defun ka:cycle (s) (append (cdr s) (list (car s))))
(defun ka:fail (msg) (setq ka:reason msg) (exit))

;; Edges carry cumulative perimeter, endpoints, tangent and length.
(defun ka:edges (pts / a b l out)
 (setq per 0.0 area 0.0)
 (mapcar '(lambda (a b)
   (if (> (setq l (distance a b)) 1e-8)
    (setq out (cons (list per a b (ka:unit (ka:- b a)) l) out)
          per (+ per l) area (+ area (ka:dot (ka:n a) b)))))
  pts (ka:cycle pts))
 (if (or (< (length out) 4) (< (abs area) 1e-10)) (ka:fail "Вырожденный контур."))
 (setq width (/ (abs area) per) hand (if (minusp area) -1.0 1.0))
 (reverse out))

;; Project both sides onto the internal bisector and keep their common span.
(defun ka:pair (e f / a b c d u v h lo hi span o i j)
 (setq a (cadr e) b (caddr e) c (cadr f) d (caddr f)
       u (nth 3 e) v (nth 3 f))
 (if (< (ka:dot u v) -0.978)
  (progn
   (setq u (ka:unit (ka:- u v)) h (* hand (ka:dot (ka:n u) (ka:- (ka:mid c d) (ka:mid a b))))
         lo (max 0.0 (ka:dot u (ka:- d a)))
         hi (min (ka:dot u (ka:- b a)) (ka:dot u (ka:- c a)))
         span (- hi lo))
   (if (and (> h (* 0.24 width)) (< h (* 2.1 width))
            (> span (* 0.05 width)))
    (progn
     (setq o (ka:+ a (ka:* (ka:n u) (/ (ka:dot (ka:n v) (ka:- d a)) (* 2.0 (ka:dot u v)))))
           i (+ (car e) lo) j (+ (car f) (- (ka:dot u (ka:- c a)) hi)))
     (list h span (list i (+ i span) e) (list j (+ j span) f)
       (ka:+ o (ka:* u lo)) (ka:+ o (ka:* u hi)) u))))))

;; A short sliver at a bend must not displace a long matched span.
;; Allow slight projection overlap only for distinct spans.
(defun ka:conflict (x y)
 (and (= (caar (cddr x)) (caar (cddr y)))
      (> (- (min (cadr x) (cadr y)) (max (car x) (car y))) (min (* width 0.06) (* 0.25 (min (- (cadr x) (car x)) (- (cadr y) (car y))))))))
(defun ka:before (x y) (< (car x) (car y)))
(defun ka:matches (edges / pool e f m s r busy used k out)
 (while edges
  (setq e (car edges) edges (cdr edges))
  (foreach f edges (if (setq m (ka:pair e f)) (setq pool (cons m pool)))))
 (setq k 0)
 (foreach m (vl-sort pool '(lambda (a b)
    (if (= (cadr a) (cadr b)) (< (car a) (car b)) (> (cadr a) (cadr b)))))
  (setq busy nil)
  (foreach s used
   (if (or (ka:conflict s (nth 2 m)) (ka:conflict s (nth 3 m))) (setq busy T)))
  (if (not busy)
   (progn
    (setq used (cons (nth 2 m) (cons (nth 3 m) used)))
    ;; Half-edge records: station, start id, end id, underlying side.
    (setq out (cons (list (caaddr m) k (1+ k) (caddr (nth 2 m)))
              (cons (list (car (nth 3 m)) (1+ k) k (caddr (nth 3 m))) out))
          ends (cons (list k (nth 4 m) (nth 6 m) (cadr m))
                (cons (list (1+ k) (nth 5 m) (ka:* (nth 6 m) -1.0) (cadr m)) ends))
          k (+ k 2)))))
 (if (null out) (ka:fail "Не найдены парные стороны."))
 (vl-sort out 'ka:before))

;; Following the polygon boundary gives a permutation of incident rays.
;; Prefer the transverse closing edge when there is a short bevel.
;; Recover the center of a faceted semicircular end cap. Check all samples.
(defun ka:round (pts / a ab ac n det h center radius)
 (if (>= (length pts) 5)
  (progn
   (setq a (car pts) ab (ka:- (last pts) a)
         ac (ka:- (nth (fix (/ (length pts) 2)) pts) a)
         n (ka:n ab) det (ka:dot n ac))
   (if (> (abs det) (* 0.14 width width))
    (progn
     (setq h (/ (- (ka:dot ac ac) (ka:dot ab ac)) (* 2.0 det))
           center (ka:+ (ka:mid a (last pts)) (ka:* n h))
           radius (distance center a))
     (if (and (< (* width 0.3) radius (* width 0.75))
              (> (distance a (last pts)) (* radius 1.85))
              (vl-every '(lambda (p) (< (abs (- (distance center p) radius)) (* 0.025 radius))) pts))
      center))))))
(defun ka:cap (a b i / start stop score mid e pos v samples circle)
 (setq start (car (nth 3 a)) stop (car (nth 3 b)) score 0.45
       mid (ka:mid (caddr (nth 3 a)) (cadr (nth 3 b))))
 (if (< stop start) (setq stop (+ stop per)))
 (foreach e edges
  (setq pos (car e))
  (if (< pos start) (setq pos (+ pos per)))
  (if (< start pos stop) (setq samples (cons (list pos (cadr e)) samples)))
  (if (and (< start pos) (< pos stop)
           (> (nth 4 e) (* width 0.45))
           (< (setq v (abs (ka:dot (nth 3 e) (caddr (assoc i ends))))) score))
   (setq mid (ka:mid (cadr e) (caddr e)) score v)))
 (if (setq circle (ka:round (append (mapcar 'cadr (vl-sort samples 'ka:before)) (list (cadr (nth 3 b))))))
  circle mid))
(defun ka:join (a b / i j x y)
 (setq i (caddr a) j (cadr b) x (caddr (nth 3 a)) y (cadr (nth 3 b)))
 (if (= i j)
  (progn
   (if (> (distance x y) (* 2.5 width)) (ka:fail "Не удалось определить торец."))
   (setq caps (cons (list i (ka:cap a b i)) caps))))
 (setq links (cons (cons i j) links)))

;; Solve sum(n*n') p = sum(n*n' a) in local coordinates.
(defun ka:node (ids / id ray p u n a b c d e h x y det center point)
 (setq a 0.0 b 0.0 c 0.0 d 0.0 e 0.0 center '(0.0 0.0))
 (foreach id ids
  (setq ray (assoc id ends) p (cadr ray) n (ka:n (caddr ray))
        x (car n) y (cadr n) h (ka:dot n p)
        a (+ a (* x x)) b (+ b (* x y)) c (+ c (* y y))
        d (+ d (* h x)) e (+ e (* h y)) center (ka:+ center p)))
 (setq center (ka:* center (/ 1.0 (length ids))) det (- (* a c) (* b b)))
 (cond ((= (length ids) 1) (setq point (cadr (assoc (car ids) caps))))
       ((> det 0.0001)
        (setq point (list (/ (- (* d c) (* b e)) det) (/ (- (* a e) (* b d)) det)))
        (if (> (distance point center) width) (setq point center)))
       (T (setq point center)))
 (foreach id ids
  (setq ray (assoc id ends))
  (if (> (distance point (cadr ray)) (* 2.5 width)) (ka:fail "Слишком большой разрыв у стыка."))
  (setq nodes (cons (cons id point) nodes)))
 point)

(defun ka:mate (i) (if (zerop (rem i 2)) (1+ i) (1- i)))
(defun ka:connect (ids / best i j v pair)
 (while (> (length ids) 1)
  (setq best 2.0)
  (foreach i ids (foreach j ids
   (if (and (< i j) (< (setq v (ka:dot (caddr (assoc i ends)) (caddr (assoc j ends)))) best))
    (setq best v pair (list i j)))))
  (setq i (car pair) j (cadr pair)
        through (cons (cons i j) (cons (cons j i) through))
        ids (vl-remove i (vl-remove j ids)))))
(defun ka:lead (i / ray p q u)
 (setq ray (assoc i ends) p (cdr (assoc i nodes)) u (caddr ray)
       q (ka:proj p (cadr ray) u))
 (if (> (distance p q) (* 1e-6 width))
  (list (ka:+ q (ka:* u (min (* 1.5 width) (* 0.25 (nth 3 ray))))))))
(defun ka:trace (i / j line)
 (setq line (list (cdr (assoc i nodes))))
 (while (and i (not (member i done)))
  (setq j (ka:mate i) done (cons i (cons j done))
        line (append line (ka:lead i) (ka:lead j) (list (cdr (assoc j nodes))))
        i (cdr (assoc j through))))
 line)
(defun ka:solve (pts / area per width hand ends links caps nodes through done edges sides l ids i r res)
 (setq edges (ka:edges pts) sides (ka:matches edges))
 (mapcar 'ka:join sides (ka:cycle sides))
 (foreach l links
  (if (not (assoc (car l) nodes))
   (progn
    (setq i (car l) ids nil)
    (while (not (member i ids)) (setq ids (cons i ids) i (cdr (assoc i links))))
    (ka:node ids) (ka:connect ids))))
 (foreach r ends
  (if (and (not (assoc (car r) through)) (not (member (car r) done)))
   (setq res (cons (ka:trace (car r)) res))))
 (foreach r ends (if (not (member (car r) done)) (setq res (cons (ka:trace (car r)) res))))
 res)

;; Each open segment must lie in the polygon. End caps can touch its edge.
(defun ka:inside (p edges / e a b hit)
 (foreach e edges
  (setq a (ka:- (cadr e) p) b (ka:- (caddr e) p))
  (if (and (not (eq (> (cadr a) 0) (> (cadr b) 0)))
           (> (- (car a) (* (cadr a) (/ (- (car b) (car a)) (- (cadr b) (cadr a))))) 0))
   (setq hit (not hit))))
 hit)
(defun ka:check (line / p q e cross)
 (while (cdr line)
  (setq p (car line) q (cadr line) line (cdr line))
  (if (or (equal p q 1e-8) (not (ka:inside (ka:mid p q) edges)))
   (ka:fail "Проверьте форму контура."))
  (foreach e edges
   (if (and (setq cross (inters p q (cadr e) (caddr e) T))
            (not (equal cross p 1e-6)) (not (equal cross q 1e-6)))
    (ka:fail "Ось выходит за границу.")))))
(defun ka:get (key data default / a) (if (setq a (assoc key data)) (cdr a) default))
(defun ka:flat (data)
 (if (not (equal (ka:get 210 data '(0.0 0.0 1.0)) '(0.0 0.0 1.0) 1e-9))
  (ka:fail "Нужен горизонтальный контур.")))
(defun ka:world (pt / x y)
 (setq x (* sx (- (car pt) (car base))) y (* sy (- (cadr pt) (cadr base))))
 (ka:+ ins (list (- (* x co) (* y sn)) (+ (* x sn) (* y co)))))
;; Read the boundary directly from the block definition.
(defun ka:vertices (data / rec pts)
 (ka:flat data)
 (foreach rec data
  (cond ((= (car rec) 10) (setq pts (cons (ka:world (cdr rec)) pts)))
        ((and (= (car rec) 42) (/= 0.0 (cdr rec))) (ka:fail "Дуговые сегменты не поддерживаются."))))
 pts)

(defun ka:source ()
 '(
   "using System;"
   "using System.IO;"
   "using System.Linq;"
   "using System.Collections.Generic;"
   "using System.Globalization;"
   ""
   "// Euclidean medial graph for polygonal strips with interior rings."
   "class Network {"
   " struct P {"
   "  public double x,y;"
   "  public P(double x,double y){this.x=x;this.y=y;}"
   "  public static P operator +(P a,P b){return new P(a.x+b.x,a.y+b.y);}"
   "  public static P operator -(P a,P b){return new P(a.x-b.x,a.y-b.y);}"
   "  public static P operator *(P a,double k){return new P(a.x*k,a.y*k);}"
   "  public double sq {get{return x*x+y*y;}}"
   "  public double len {get{return Math.Sqrt(sq);}}"
   "  public double dot(P b){return x*b.x+y*b.y;}"
   "  public double cross(P b){return x*b.y-y*b.x;}"
   "  public override string ToString(){return x.ToString(\"F9\")+\" \"+y.ToString(\"F9\");}"
   " }"
   " class Segment {"
   "  public P a,b;"
   "  public Segment(P p,P q){a=p;b=q;}"
   "  public double dist(P p){"
   "   P u=b-a;return (p-a-u*Math.Max(0,Math.Min(1,(p-a).dot(u)/u.sq))).len;"
   "  }"
   " }"
   " static List<Segment> boundary=new List<Segment>();"
   " static List<Segment>[] bins;"
   " static double bottom,binSize;"
   " static void Index(){"
   "  bottom=boundary.Min(s=>s.a.y);"
   "  binSize=(boundary.Max(s=>s.a.y)-bottom)/256;"
   "  bins=Enumerable.Range(0,257).Select(i=>new List<Segment>()).ToArray();"
   "  foreach(var s in boundary)"
   "   for(int j=(int)((Math.Min(s.a.y,s.b.y)-bottom)/binSize);j<=(int)((Math.Max(s.a.y,s.b.y)-bottom)/binSize);j++)bins[j].Add(s);"
   " }"
   " static bool Inside(P p){"
   "  bool inside=false;"
   "  int bin=(int)((p.y-bottom)/binSize);if(bin<0||bin>=bins.Length)return false;"
   "  foreach(var s in bins[bin]){"
   "   P a=s.a,b=s.b;"
   "   if((a.y>p.y)!=(b.y>p.y) && p.x<a.x+(b.x-a.x)*(p.y-a.y)/(b.y-a.y))inside=!inside;"
   "  }"
   "  return inside;"
   " }"
   " static bool Safe(P a,P b){"
   "  P d=b-a;"
   "  foreach(var s in boundary){"
   "   P v=s.b-s.a;"
   "   double det=d.cross(v);"
   "   if(Math.Abs(det)<1e-12)continue;"
   "   double t=(s.a-a).cross(v)/det, u=(s.a-a).cross(d)/det;"
   "   if(t>1e-8&&t<1-1e-8&&u>=-1e-9&&u<=1+1e-9)return false;"
   "  }"
   "  return Inside((a+b)*.5);"
   " }"
   " static List<P> sites=new List<P>();"
   " static double step;"
   " static long Key(int a,int b){return ((long)Math.Min(a,b)<<32)+(uint)Math.Max(a,b);}"
   " class Node {"
   "  public P p;"
   "  public double r2;"
   "  public int a,b,c;"
   "  public Dictionary<Node,double> adj=new Dictionary<Node,double>();"
   " }"
   " static Dictionary<long,Node> pending=new Dictionary<long,Node>();"
   " static List<Node> graph=new List<Node>();"
   " static void Link(Node n,int i,int j){"
   "  long k=Key(i,j);"
   "  Node m;"
   "  if(!pending.TryGetValue(k,out m)){pending[k]=n;return;}"
   "  pending.Remove(k);"
   "  double chord=(sites[i]-sites[j]).sq;"
   "  // Relative aperture of the two nearest boundary sites."
   "  double strength=chord/(4*Math.Max(n.r2,m.r2));"
   "  if(chord<=step*step*1.00001 && (m.p-n.p).sq>step*step && !Safe(n.p,m.p))return;"
   "  m.adj[n]=strength;n.adj[m]=strength;"
   " }"
   " static void Finish(Node n,int count){"
   "  if(n.a>=count||n.b>=count||n.c>=count||!Inside(n.p))return;"
   "  graph.Add(n);"
   "  Link(n,n.a,n.b);Link(n,n.b,n.c);Link(n,n.c,n.a);"
   " }"
   " static void Toggle(HashSet<long> rim,int a,int b){"
   "  long k=Key(a,b);if(!rim.Add(k))rim.Remove(k);"
   " }"
   " // Sweep the sites in x order. Retire circumcircles behind the sweep."
   " static void Build(){"
   "  sites=sites.Distinct().OrderBy(p=>p.x).ThenBy(p=>p.y).ToList();"
   "  int count=sites.Count;"
   "  double size=sites.Max(p=>p.len)*16;"
   "  sites.Add(new P(-size,-size));sites.Add(new P(size,-size));sites.Add(new P(0,size));"
   "  var live=new List<Node>{new Node{a=count,b=count+1,c=count+2,p=new P(0,-size/4),r2=size*size*1.5625}};"
   "  var rim=new HashSet<long>();"
   "  for(int k=0;k<count;k++){"
   "   P p=sites[k];rim.Clear();"
   "   for(int t=live.Count-1;t>=0;t--){"
   "    Node n=live[t];P d=p-n.p;"
   "    if(d.x>0 && d.x*d.x>n.r2+1e-10)Finish(n,count);"
   "    else if(d.sq<=n.r2+1e-11){"
   "     Toggle(rim,n.a,n.b);Toggle(rim,n.b,n.c);Toggle(rim,n.c,n.a);"
   "    }else continue;"
   "    live[t]=live[live.Count-1];live.RemoveAt(live.Count-1);"
   "   }"
   "   foreach(long key in rim){"
   "    int i=(int)(key>>32),j=(int)key;"
   "    P u=sites[i]-p,v=sites[j]-p;double det=2*u.cross(v);"
   "    if(Math.Abs(det)<1e-12)continue;"
   "    P offset=new P(v.y*u.sq-u.y*v.sq,u.x*v.sq-v.x*u.sq)*(1/det);"
   "    live.Add(new Node{a=i,b=j,c=k,p=p+offset,r2=offset.sq});"
   "   }"
   "  }"
   "  foreach(var n in live)Finish(n,count);"
   " }"
   " static void Drop(Node n,Node m){n.adj.Remove(m);m.adj.Remove(n);}"
   " static void Prune(){"
   "  var q=new Queue<Node>(graph.Where(n=>n.adj.Count==1));"
   "  while(q.Count>0){"
   "   Node n=q.Dequeue();if(n.adj.Count!=1)continue;"
   "   Node m=n.adj.Keys.First();"
   "   if(n.adj[m]>.87 && n.r2>step*step*.36)continue;"
   "   Drop(n,m);if(m.adj.Count==1)q.Enqueue(m);"
   "  }"
   " }"
   " static void Simplify(List<Node> path,int lo,int hi,List<P> pts){"
   "  if(hi<=lo)return;"
   "  P a=path[lo].p,b=path[hi].p;"
   "  if(hi==lo+1){if((b-a).len>1e-7)pts.Add(b);return;}"
   "  var edge=new Segment(a,b);"
   "  double worst=0;int split=(lo+hi)/2;"
   "  if((a-b).len>1e-7){"
   "   for(int i=lo+1;i<hi;i++){"
   "    double error=edge.dist(path[i].p)/Math.Max(step*.08,Math.Sqrt(path[i].r2)*.012);"
   "    if(error>worst){worst=error;split=i;}"
   "   }"
   "   if(worst<=1&&Safe(a,b)){pts.Add(b);return;}"
   "  }"
   "  Simplify(path,lo,split,pts);Simplify(path,split,hi,pts);"
   " }"
   " static HashSet<Node> junctions;"
   " static List<List<P>> lines=new List<List<P>>();"
   " static void Trace(Node start){"
   "  while(start.adj.Count>0){"
   "   var path=new List<Node>{start};Node n=start;"
   "   do{"
   "    Node m=n.adj.Keys.First();Drop(n,m);path.Add(m);n=m;"
   "   }while(!junctions.Contains(n)&&n.adj.Count>0);"
   "   var pts=new List<P>{start.p};"
   "   Simplify(path,0,path.Count-1,pts);"
   "   if(pts.Count>=2)lines.Add(pts);"
   "  }"
   " }"
   " // Collapse a tiny connector within the clearance disk of a junction."
   " static void Clean(){"
   "  var degree=new Dictionary<P,int>();"
   "  foreach(var l in lines)foreach(var p in new[]{l.First(),l.Last()}){"
   "   if(!degree.ContainsKey(p))degree[p]=0;"
   "   degree[p]++;"
   "  }"
   "  foreach(var l in lines.ToArray()){"
   "   if(l.Count!=2)continue;"
   "   P a=l[0],b=l[1];double len=(a-b).len;"
   "   if(len>step*10)continue;"
   "   double clear=boundary.Min(e=>e.dist(a));"
   "   if(len>.12*clear)continue;"
   "   if(degree[a]==1&&degree[b]==1)continue;"
   "   P target=degree[a]==1?b:degree[b]==1?a:(a+b)*.5;"
   "   lines.Remove(l);"
   "   foreach(var r in lines){"
   "    if(r[0].Equals(a)||r[0].Equals(b))r[0]=target;"
   "    if(r.Last().Equals(a)||r.Last().Equals(b))r[r.Count-1]=target;"
   "   }"
   "   degree[target]=degree[a]+degree[b]-2;"
   "  }"
   "  // Continue the axis to a flat end if a transverse edge spans the strip."
   "  foreach(var l in lines)for(int side=0;side<2;side++){"
   "   int k=side==0?0:l.Count-1;"
   "   P p=l[k];if(degree[p]!=1)continue;"
   "   P u=p-l[side==0?1:k-1];if(u.len<1e-7)continue;"
   "   u=u*(1/u.len);"
   "   double radius=boundary.Min(e=>e.dist(p));"
   "   foreach(var e in boundary){"
   "    P v=e.b-e.a,d=(e.a+e.b)*.5-p;"
   "    if(v.len<1.65*radius||v.len>2.5*radius||Math.Abs(v.dot(u))>.27*v.len)continue;"
   "    if(d.dot(u)<.65*radius||d.len>1.45*radius||Math.Abs(d.cross(u))>.25*radius)continue;"
   "    d=d*.999999;if(Safe(p,p+d)){if(k==0)l.Insert(0,p+d);else l.Add(p+d);break;}"
   "   }"
   "  }"
   " }"
   " static void Validate(){"
   "  // Reject intersections and touching rings instead of treating overlaps as holes."
   "  var sorted=boundary.OrderBy(e=>Math.Min(e.a.x,e.b.x)).ToArray();"
   "  for(int i=0;i<sorted.Length;i++){"
   "   var a=sorted[i];P u=a.b-a.a;"
   "   for(int j=i+1;j<sorted.Length;j++){"
   "    var b=sorted[j];if(Math.Min(b.a.x,b.b.x)>Math.Max(a.a.x,a.b.x))break;"
   "    if(a.a.Equals(b.b)||a.b.Equals(b.a))continue;"
   "    P v=b.b-b.a;"
   "    if(a.dist(b.a)<1e-8||a.dist(b.b)<1e-8||b.dist(a.a)<1e-8||b.dist(a.b)<1e-8||"
   "      (u.cross(b.a-a.a)*u.cross(b.b-a.a)<0 && v.cross(a.a-b.a)*v.cross(a.b-b.a)<0))"
   "      throw new Exception(\"Intersecting contours\");"
   "   }"
   "  }"
   " }"
   " static void Main(string[] args){"
   "  System.Threading.Thread.CurrentThread.CurrentCulture=CultureInfo.InvariantCulture;"
   "  try{"
   "   string[] rows=File.ReadAllLines(args[0]);int pos=0;"
   "   P origin=new P();double perimeter=0,area=0;"
   "   while(pos<rows.Length){"
   "    int count=int.Parse(rows[pos++]);var ring=new List<P>();"
   "    for(int i=0;i<count;i++){"
   "     var s=rows[pos++].Split(' ');P p=new P(double.Parse(s[0]),double.Parse(s[1]));"
   "     if(pos==2)origin=p;ring.Add(p-origin);"
   "    }"
   "    double sum=0;"
   "    for(int i=0;i<count;i++){"
   "     P a=ring[i],b=ring[(i+1)%count];if((a-b).len<1e-7)continue;"
   "     boundary.Add(new Segment(a,b));sum+=a.cross(b);perimeter+=(a-b).len;"
   "    }"
   "    area+=Math.Abs(sum);"
   "   }"
   "   Validate();"
   "   step=Math.Max(perimeter/180000,Math.Min(area/perimeter/24,boundary.Min(s=>(s.a-s.b).len)/2));"
   "   foreach(var s in boundary){"
   "    int count=(int)Math.Ceiling((s.b-s.a).len/step);"
   "    for(int i=0;i<count;i++)sites.Add(s.a+(s.b-s.a)*((double)i/count));"
   "   }"
   "   Index();Build();Prune();"
   "   junctions=new HashSet<Node>(graph.Where(n=>n.adj.Count!=2&&n.adj.Count>0));"
   "   foreach(Node n in junctions)Trace(n);"
   "   foreach(Node n in graph)if(n.adj.Count>0)Trace(n);"
   "   Clean();"
   "   using(var f=new StreamWriter(args[1])){"
   "    foreach(var line in lines){"
   "     for(int i=1;i<line.Count;i++)if(!Safe(line[i-1],line[i]))throw new Exception(\"Boundary crossing\");"
   "     f.WriteLine(line.Count);"
   "     foreach(P p in line)f.WriteLine(p+origin);"
   "    }"
   "   }"
   "  }catch(Exception ex){File.WriteAllText(args[1],\"ERROR \"+ex.Message);Environment.ExitCode=1;}"
   " }"
   "}"
 ))
(defun ka:quote (value) (strcat "\"" value "\""))
(defun ka:run (cmd / shell status)
 (setq shell (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
 (if (vl-catch-all-error-p shell) (ka:fail "Для расчёта сети нужен Windows Script Host."))
 (setq status (vl-catch-all-apply 'vlax-invoke-method (list shell 'Run cmd 0 :vlax-true)))
 (vlax-release-object shell)
 (and (not (vl-catch-all-error-p status)) (= status 0)))
(defun ka:prepare (stem / root compiler file exe f row)
 (setq root (strcat (getenv "WINDIR") "\\Microsoft.NET\\")
       compiler (findfile (strcat root "Framework64\\v4.0.30319\\csc.exe")))
 (if (null compiler) (setq compiler (findfile (strcat root "Framework\\v4.0.30319\\csc.exe"))))
 (if (null compiler) (ka:fail "Для нескольких контуров нужен .NET Framework 4 с компилятором C#."))
 (setq file (strcat stem ".cs") exe (strcat stem ".exe"))
 (princ "\nПодготовка расчёта сети...")
 (if (null (setq f (open file "w"))) (ka:fail "Нет доступа к папке временных файлов."))
 (foreach row (ka:source) (write-line row f))
 (close f)
 (if (not (and (ka:run (strcat (ka:quote compiler) " /nologo /optimize+ /target:winexe /out:"
                             (ka:quote exe) " " (ka:quote file))) (findfile exe)))
  (ka:fail "Не удалось подготовить модуль сети. Проверьте доступ к .NET Framework и временной папке."))
 exe)
(setq ka:engine nil)
(defun ka:network (polys / stem cmd f src dst ring pts p z count ln lines row)
 (vl-load-com)
 (setq stem (strcat (getenv "LOCALAPPDATA") "\\KPTAxis4"))
 (if (not (vl-file-directory-p stem)) (vl-mkdir stem))
 (if (not (vl-file-directory-p stem)) (ka:fail "Нет доступа к папке KPTAxis4."))
 (setq stem (strcat stem "\\network-" (itoa (vla-get-HWND (vlax-get-acad-object)))))
 (if (not (and ka:engine (findfile ka:engine))) (setq ka:engine (ka:prepare stem)))
 (setq src (strcat stem ".in") dst (strcat stem ".out")
       z (ka:get 38 (car polys) 0.0))
 (foreach ring polys
  (if (not (equal z (ka:get 38 ring 0.0) 1e-7)) (ka:fail "Контуры на разных высотах."))
  (setq pts (cons (reverse (ka:vertices ring)) pts)))
 (setq f (open src "w"))
 (if (null f) (ka:fail "Не удалось записать геометрию."))
 (foreach ring pts
  (write-line (itoa (length ring)) f)
  (foreach p ring (write-line (strcat (rtos (car p) 2 10) " " (rtos (cadr p) 2 10)) f)))
 (close f)
 (princ (strcat "\nKPTAXIS 4. Расчёт сети, контуров: " (itoa (length polys)) "..."))
 (setq cmd (strcat (ka:quote ka:engine) " " (ka:quote src) " " (ka:quote dst)))
 (if (or (not (ka:run cmd)) (null (setq f (open dst "r"))))
  (ka:fail "Не удалось рассчитать сеть. Проверьте пересечения границ и разрешение на запуск модуля."))
 (while (setq row (read-line f))
  (setq count (atoi row) ln nil)
  (if (< count 2) (progn (close f) (ka:fail "Ошибка данных сети.")))
  (repeat count
   (setq row (read-line f))
   (if (or (null row) (null (setq p (vl-string-search " " row))))
    (progn (close f) (ka:fail "Неполные данные сети.")))
   (setq ln (cons (list (atof (substr row 1 p)) (atof (substr row (+ p 2)))) ln)))
  (setq lines (cons ln lines)))
 (close f)
 (if (null lines) (ka:fail "Не найдены участки оси."))
 (cons (+ (caddr ins) (* sz (- z (caddr base)))) lines))
(defun ka:read (en / data typ base ins sx sy sz sn co block obj polys verts rec origin z lines line
                    area per width hand edges)
 (setq data (entget en) typ (ka:get 0 data "")
       base '(0.0 0.0 0.0) ins base sx 1.0 sy 1.0 sz 1.0 co 1.0 sn 0.0)
 (ka:flat data)
 (if (= typ "INSERT")
  (progn
   (setq block (tblsearch "BLOCK" (ka:get 2 data ""))
         base (cdr (assoc 10 block)) ins (cdr (assoc 10 data))
         sx (ka:get 41 data 1.0) sy (ka:get 42 data 1.0) sz (ka:get 43 data 1.0)
         co (cos (ka:get 50 data 0.0)) sn (sin (ka:get 50 data 0.0))
         obj (cdr (assoc -2 block)))
   (while (and obj (/= "ENDBLK" (ka:get 0 (setq rec (entget obj)) "")))
    (if (and (= "LWPOLYLINE" (ka:get 0 rec "")) (= 1 (logand 1 (ka:get 70 rec 0))))
     (setq polys (cons rec polys)))
    (setq obj (entnext obj)))
   (if (null polys) (ka:fail "В блоке нет замкнутых полилиний LWPOLYLINE."))
   (setq data (car polys))))
 (if (cdr polys) (ka:network polys)
 (progn
 (if (or (/= "LWPOLYLINE" (ka:get 0 data "")) (zerop (logand 1 (ka:get 70 data 0))))
  (ka:fail "Выберите блок или замкнутую легкую полилинию."))
 (setq verts (ka:vertices data))
 (setq origin (car verts) z (+ (caddr ins) (* sz (- (ka:get 38 data 0.0) (caddr base))))
       verts (mapcar '(lambda (p) (ka:- p origin)) verts)
       edges (ka:edges verts) lines (ka:solve verts))
 (foreach line lines (ka:check line))
 (cons z (mapcar '(lambda (ln) (mapcar '(lambda (p) (ka:+ p origin)) ln)) lines)))))

(defun ka:draw (en / result layer ln closed)
 (setq result (ka:read en) layer "KPT_AXIS")
 (if (not (tblsearch "LAYER" layer))
  (if (not (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
               '(100 . "AcDbLayerTableRecord") (cons 2 layer) '(70 . 0) '(62 . 1) '(6 . "Continuous"))))
   (ka:fail "Не удалось создать слой KPT_AXIS.")))
 (if (or (minusp (cdr (assoc 62 (tblsearch "LAYER" layer))))
         (/= 0 (logand 5 (cdr (assoc 70 (tblsearch "LAYER" layer))))))
  (ka:fail "Включите, разморозьте и разблокируйте слой KPT_AXIS."))
 (foreach ln (cdr result)
  (setq closed (and (> (length ln) 3) (equal (car ln) (last ln) 1e-8)))
  (if closed (setq ln (reverse (cdr (reverse ln)))))
  (if (not (entmake (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
                '(100 . "AcDbPolyline") (cons 90 (length ln)) (cons 70 (if closed 1 0)) (cons 38 (car result)))
              (mapcar '(lambda (p) (cons 10 p)) ln))))
   (ka:fail "Ошибка создания. Отмените команду через Ctrl+Z.")))
 (princ (strcat "\nKPT_AXIS: " (itoa (length (cdr result))) " полилиний создано.")))
(defun c:KPTAXIS (/ *error* ka:reason pick)
 (defun *error* (msg) (princ (strcat "\nKPTAXIS: " (if ka:reason ka:reason msg))) (princ))
 (if (setq pick (entsel "\nВыберите блок зоны или замкнутую полилинию: ")) (ka:draw (car pick)))
 (princ))
(princ "\nKPTAXIS 4 загружен. Введите KPTAXIS и выберите блок зоны.")
(princ)
