# DLMAPS
DLMAPS = Description Logic Maps: Ontology-Based Spatial Queries to Digital City Maps

#### Project Page: [www.michael-wessel.info/thesis.html](https://www.michael-wessel.info/thesis.html#dlmaps-description-logic-maps)

## About

Another piece of Common Lisp & CLIM (Common Lisp Interface Manager)
legacy software from my quarter century-old Lisp archive :-) It still
works flawlessly in 2021. Tested with LispWorks 6.1 & CLIM on Ubuntu,
32bit Motif port. Not sure about Windows.

A prototypical ontology-based spatial information system, capable of
answering complex ontology-based spatial queries. The program /
framework was written between 2003 and 2005, as part of my PhD thesis.
Here you can find [more details about
DLMAPS](https://www.michael-wessel.info/dlmaps.html), including
publications.

DLMAPS can be considered the first hybrid ontology-based geographical
information system that relies on Description Logic reasoning. *In a
sense, its spatio-thematic query language is an ancient predecessor of
GeoSPARQL.* It features a rich ontology-based spatial query language to
so-called "substrates". Substrates subsume Description Logic ABoxes,
RDFs graphs, property graphs, and other graph-like knowledge
representation structures. A unique feature of the substrate data
model is that their nodes are not simply symbols, but can have complex
structure, i.e., are geometric objects (polygons, lines, points) in an
Euclidean (geometric) space. This complex (geometric, metric,
topological) structure / space can then be queried with a complex
ontology-based query language. DLMAPS' query language encompasses
vocabulary and expressive means for formulating qualitative spatial
relationships (RCC relations), as well as metric, geometric, and
thematic constraints.

The software in this repository is a cut-down version of the original
DLMAPS. The full version was also capable of using the Racer
description logic reasoner for ABox query answering (i.e., in a hybrid
way). Here, a special-purpose Description Logic reasoner, called
["MiDeLoRa" (for Michael's Description Logic
Reasoner)](https://github.com/lambdamikel/MiDeLoRa), is used for
answering the ontology-based parts of the queries instead. MiDeLoRa's
ABox is a special geometric map substrate in this instantiation; i.e.,
the ABox nodes / individuals are geometric objects, and their spatial
properties are hence intrinsicially ("analogical") represented, and
can be queried.

DLMAPS is an instantiation of a general framework: the **substrate
representation, reasoning, and querying framework**, as described in
my 2005 PhD thesis. Another instantiations of this framework was used
for realizing the **new Racer Query Language (nRQL)** of the Racer OWL
/ Description Logic reasoner. nRQL was first included with Racer in ~
2004. Racer is OpenSource these days as well:
[https://github.com/ha-mo-we/Racer/](https://github.com/ha-mo-we/Racer/).

nRQL / DLMAPS provided the first Description Logic ABox expressive,
conjunctive query language with a [heuristic query
optimizer](https://github.com/lambdamikel/DLMAPS/blob/main/src/query/optimizer21.lisp)
that drastically improved query performance (i.e., frequently by
several orders of magnitude). The query planner / optimizer was based
on query rewriting, sub-goal / conjunct reordering, and query
inference (i.e., identification and removal of implied and hence
redundant sub-queries, identification of inconsistent, tautological,
or subsumed sub-queries in combination with caching, query
realization, etc.)  Many of these ideas and techniques have later been
adapted, adopted, and analyzed somewhat more theoretical by other
researchers in the Semantic Web and Description Logics field, and have
been applied to SPARQL and GeoSPARQL as well. Our implemented and
documented techniques for geospatial, ontology-based query answering
predate subsequent work on GeoSPARQL by years, yet there are almost no
citations of our work.

But back to DLMAPS: 

![dlmaps-2](pics/dlmaps-2.png)

Here are a few example queries (these can directly be entered into 
the "Query Inspector" by typing their respective function names;
these pre-defined queries are in the files 
[`src/map-viewer/q-queries.lisp`](./src/map-viewer/q-queries.lisp)): 

```
(defun q1 ()
  (let ((q '(?*x wohngebiet))
        (v '(?*x)))

    (inspector-answer-query q v
                            "Show all residential areas.")))

(defun q3 ()
  (let ((q 
	 '(and 
	   (?*x wohngebiet)
	   (?*y gruenflaeche)
	   (?*x ?*y ec)))
        (v '(?*x ?*y)))

    (inspector-answer-query q v "Show all residential areas that have
                                 some adjacent (EC Externally
                                 Connected) green areas.")))

(defun q7 ()
  (let ((q 
	 '(and (?*x (or teich see)) 
	   (?*x ?*y ec)
	   (?*y (or fluss bach))
	   (?*y ?*z (or ec po)) 
	   (?*z wohngebiet) 
	   (?*x ?*w pp)
	   (?*w park)))
        (v '(?*x ?*y ?*z ?*w)))

    (inspector-answer-query q v
                            "Environmental protection monitoring: Show
                            all creeks or rivers that cross (RCC
                            relation EC or PO) a residential area that
                            flows into a lake or pond that is
                            contained in a park. ")))

(defun q12 ()
  (let ((q
         `(?*x 
	   (and 
	    wohnen
	    (some ec
		  (and wiese-weide
		       (or (some tppi teich-nicht-schiffbar)
			   (some ntppi teich-nicht-schiffbar))))
	    (or (some tppi oeffentliches-gebaeude)
		(some ntppi oeffentliches-gebaeude))
	    (all ec (or wiese-weide parkplatz)))))
        (v '(?*x)))

    (inspector-answer-query q v
                            "Identify high quality residential areas:
                            Show all residential areas containing some
                            buildings (RCC relation TPPI union NTPPI)
                            that have an adjacent (RCC relation EC)
                            meadow that contains a lake or
                            pond. Moreover, all areas adjacent to the
                            residential area have to be parking lots
                            or meadows.")))

(defun q13 ()
  (let ((q 
	 '(and (?*wohngebiet wohngebiet)
	   (?*u-bahn-station u-bahn-station)
	   (?u-bahn-station ?wohngebiet (:inside-epsilon 100))
	   (?*wohngebiet ?*teich :contains)
	   (?*teich (or teich see))))
        (v '(?*wohngebiet ?*u-bahn-station ?*teich)))

    (inspector-answer-query q v 
			    "Identify high quality residential areas:
                            Show all residential areas containing a
                            lake or pond, such that a subway station
                            is close by, i.e., in the vicinity of 100
                            meters around the epsilon buffer area of
                            the living area `(:inside-epsilon 100)`.")))


(defun q14 ()
  (let ((q 
	 '(and 
	   ;; note: Q operator not implemented in MIDELORA: 
	   ;; (?*x (and wohngebiet (at-least 8 ntppi gebaeude)))
	   ;; hence: 
	   (?*x (and wohngebiet (at-least 8 ntppi top)))
	   (?x (:satisfies 
		(and (geometry::is-geom-polygon-p object)
		     (> (geometry:calculate-area object) 50000))))))
        (v '(?*x)))

    (inspector-answer-query q v
                            "Show all residential areas that have an
                            area of at least 50000 m^2 and contain at
                            least 8 buildings (RCC relation
                            NTPPI).")))


(defun q17 ()
  (let ((q 
	 '(and 
	   (?*wohngebiet wohngebiet)
	   (?*wohngebiet (ALL EC (not (or industrie gewerbe))))
	   (?*wohngebiet ?*gebaeude :contains)
	   (?*gebaeude gebaeude)
	   (?kirche ?wohngebiet (:inside-epsilon 200))
	   (?*u-bahn-station u-bahn-station)
	   (?u-bahn-station ?wohngebiet (:inside-epsilon 100))
	   (?*wohngebiet ?*teich :contains)
	   (?*teich (or teich see))
	   (?*kirche kirche)))
        (v
         '(?*wohngebiet 
           ?*gebaeude
           ?*kirche 
           ?*u-bahn-station
           ?*teich)))

    (inspector-answer-query q v
                            "Show all residential areas such that all
                             adjacent are NOT industrial areas /
                             industrial parks, and it contains some
                             buildings. Moreover, we require that it
                             contains a lake or pond, and that a
                             subway station and a church are close
                             by (within the area's 100-meter
                             resp. 200-meter outer epsilon buffer
                             area).")))
```

Here are some pictures for illustration: 

![dlmaps-1](pics/dlmaps-1.png)

![dlmaps-3](pics/dlmaps-3.png)

![dlmaps-4](pics/dlmaps-4.png)

![dlmaps-6](pics/dlmaps-6.png)

![dlmaps-7](pics/dlmaps-7.png)

![dlmaps-10](pics/dlmaps-10.png)

## Papers 

[See the DLMAPS homepage.](https://www.michael-wessel.info/dlmaps.html)

## Usage / Loading

Adjust the logical pathname translations in `dlmaps-sysdcl.lisp` to
match your environment. Then, simply do a load, and start the program
with `(dlmaps)` followed by `(dlmaps-demo)`. Load the `maps/va4.sqd`
map from the "Map Viewer" via "Load SQD Map" menu. When the map has
loaded, go to the "Query Inspector" frame / window. Here, you can
enter one of 20 pre-defined queries and get it executed, simply type
`q1` to `q19` into the "Query Processor" console pane. Some queries
(e.g., `q17`) will take some time to execute the first time. Also,
queries that use an `(all ...)` quantifier will require that you
"close the roles" first - this can be done right after the SQD map was
loaded, using the menu item "Close Roles" from the "Map Viewer"
menu. Enjoy!

## Running on a Symbolics Lisp Machine

Since December 2026, DLMAPS also runs on Genera 8.3 with CLIM 2.0, on the
[Symbolics XL1200 core](https://github.com/MiSTer-devel/Symbolics-XL1200_MiSTer)
for the MiSTer FPGA: the map viewer, the result inspector, the ontology browser,
and the queries. [GENERA.md](GENERA.md) has the porting notes and the results of
each query.

![The va4 map in the Map Viewer on Genera](pics/genera-va4.png)

![The twelve answers of q6 in the Result Inspector](pics/genera-q6.png)

![An answer of q7, the stream that flows from a residential area into a pond in a park](pics/genera-q7.png)

![q16, the same question as q7 with the geometric predicates touches, crosses and contains](pics/genera-q16.png)

![The geographic TBox in the DAG browser](pics/genera-ontology.png)

To install and run it:

1. Put DLMAPS on the machine. Either restore its distribution from
   [Symbolics-XL1200-Programs](https://github.com/lambdamikel/Symbolics-XL1200-Programs),
   which puts the sources, the compiled files and the maps in
   `SYS:CONTRIBUTED;DLMAPS;`, or copy the sources over FTP, from a Unix
   computer: `src/genera-upload.sh ADDRESS` puts them in `>lispm>dlmaps>` on
   the machine's file system (about 220 files, and the maps `small.sqd` and
   `va4.sqd`). On the MiSTer core, the script stops after 70 FTP connections,
   because the core crashes at about the 92nd: reboot the machine, log in, and
   go on as the script says. The loader takes DLMAPS's directory from its own,
   so DLMAPS can be anywhere.
2. After logging in, type:
   ```
   Start GC :Ephemeral Yes :Dynamic No
   Load File SYS:CONTRIBUTED;DLMAPS;DLMAPS-GENERA-SYSDCL.LISP
   (fcl-user::load-dlmaps)
   ```
   (or `Load File XL1200:>lispm>dlmaps>dlmaps-genera-sysdcl.lisp` after
   `genera-upload.sh`). Loading takes about ten minutes. After
   `genera-upload.sh`, the first time compiles all 148 files, which takes
   several boots (each `(fcl-user::load-dlmaps)` goes on where the last one
   stopped). Press `Function M` first to turn off MORE processing in the
   Listener, or Space whenever it stops at `**MORE**`.
3. `(fcl-user::dlmaps-demo)` opens the Map Viewer and the Result Inspector. In
   the Map Viewer, type `Load SQD Map` and pick `va4`. On the MiSTer core this
   takes about 50 minutes.
4. In the Result Inspector's Query Processor, type `q1` to `q19`, one at a
   time: start a query only when the last one has finished.

Most queries take seconds to minutes. q12 and q17 need more memory than the
MiSTer core leaves after loading `va4.sqd`. q13, q14, q15, q17 and q19 mix map
and ABox variables, which needs a hybrid map; the demo's map is a spatial ABox,
so they don't give the answers they were written for. GENERA.md has the
details.
