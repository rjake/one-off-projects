# Places to Climb

This folder has two major purposes:

* extracting metadata from mountain project
* creating [this app](https://connect.posit.cloud/rjake/content/019d188d-502b-1ea7-e17c-14330266e991) on https://connect.posit.cloud

![screenshop of climbing app](img/app.png)

## Metadata for Climbing Routes
This repo pulls the descriptions of routes on Mountain Project and identifies a 
variety of tags such as: "fun", "slab", "technical", "scenic", "warm up", as well 
as less ideal attributes such as "scary", "rusty", "chossy", etc.

For example, data for NC can be found [here](./NC/final_route_metadata.csv)

From, there, an analysis can be used to find areas that may appeal to you. 

Here is a quick example of the routes at Linville Gorge

![metrics at Linville Gorge](img/linville-gorge.png)

Here is an example of the fields present in the data:
```yaml
route_id: 1.0716319e+08
route: Waste A Bit
location: 2. Northern Mountains Region > Linville Gorge > Table Rock
url: https://www.mountainproject.com/route/107163191/waste-a-bit
avg_stars: 2.9
rating: 5.10+
pitches: 1.0
length: 90.0
x: -81.88519
y: 35.88831
region_1: 2. Northern Mountains Region
region_2: Linville Gorge
region_3: Table Rock
region_4: .na
description: 
  This is a great route for Table Rock.  It has a long section of quality
  climbing to the anchors.  A good bit of route finding and a technical sequence keep
  this interesting.  Not to mention a sweet roof pull!  Start just to the left of
  White Lightning on a slab.  Move up to a short right facing corner.  Step left onto
  the face and move straight up to a bolt at the bulge.  Make some tricky moves left
  to another bolt at the base of the roof.  Plug some gear before attempting to clip
  the bolt above the roof.  Make the very difficult clip to the rusty bolt above the
  roof.  Pull the wildly overhanging roof making use of what few holds it has to offer.  Stand
  up and wander up the easy slab to a bolt and then to the anchors.
protection: 
  Single rack, tri-cams, nuts, a few 24" runners, and four bolts to a two
  bolt anchor.  The NC Select guide suggests a #4 camalot, but the placement is around
  a lot of loose rock and is protected better once you step around the starting corner
  with some passive gear.  Rap with a 60m.
text: 
  waste a bit: this is a great route for table rock.  it has a long section of
  quality climbing to the anchors.  a good bit of route finding and a technical sequence
  keep this interesting.  not to mention a sweet roof pull!  start just to the left
  of white lightning on a slab.  move up to a short right facing corner.  step left
  onto the face and move straight up to a bolt at the bulge.  make some tricky moves
  left to another bolt at the base of the roof.  plug some gear before attempting
  to clip the bolt above the roof.  make the very difficult clip to the rusty bolt
  above the roof.  pull the wildly overhanging roof making use of what few holds it
  has to offer.  stand up and wander up the easy slab to a bolt and then to the anchors.
bad_tags: rust
feature_tags: face, roof, slab
other_tags: difficult, tricky
skill: technical
good_tags: easy, good, great, interesting
bad_ind: 1
good_ind: 1
fun_ind: 1
pretty_ind: 0
boulder_ind: 0
rope_ind: 1
trad_ind: 1
sport_ind: 0
tr_ind: 0
```
