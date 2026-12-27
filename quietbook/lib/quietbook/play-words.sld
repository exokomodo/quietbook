;;; (quietbook play-words) — the words the Play room knows. To teach it one, add it to a list here, in lowercase.
;;; Each word goes in one list only. Plurals that follow the rules, such as "kitties", are understood without an entry.
(define-library (quietbook play-words)
  (export play-picture-words play-other-words play-odd-plurals play-vocabulary)
  (import (scheme base))
  (begin
    ;; (picture word ...). Each picture is one of `play-pictures` in (quietbook play-pictures). A color is a paint splash.
    (define play-picture-words
      '((sun "sun" "sunny" "sunshine" "sunlight" "sunrise" "sunset" "sunbeam")
        (moon "moon" "moonlight" "moonbeam" "full moon" "half moon" "crescent moon" "luna")
        (star "star" "starry" "starlight" "twinkle" "twinkle twinkle" "little star" "shooting star" "gold star"
          "superstar")
        (cat "cat" "kitty" "kitten" "kitty cat" "kittycat" "pussycat" "tomcat" "tabby" "meow" "meow meow" "mew"
          "purr")
        (dog "dog" "puppy" "doggy" "doggie" "pup" "puppy dog" "doggy dog" "pooch" "hound" "poodle" "beagle" "mutt"
          "sheepdog" "sheep dog" "wiener dog" "woof" "woof woof" "bow wow" "arf" "ruff" "bark")
        (dino "dino" "dinosaur" "t rex" "t-rex" "trex" "tyrannosaurus" "tyrannosaurus rex" "raptor" "triceratops"
          "stegosaurus" "brontosaurus" "baby dino" "rawr" "roar")
        (rocket "rocket" "rocket ship" "rocketship" "spaceship" "space ship" "spacecraft" "space shuttle" "blast off"
          "blastoff")
        (tree "tree" "pine" "pine tree" "oak" "oak tree" "palm tree" "apple tree" "christmas tree" "evergreen"
          "treetop" "leaf" "branch" "woods" "forest")
        (flower "flower" "rose" "daisy" "tulip" "sunflower" "lily" "dandelion" "buttercup" "blossom" "bloom" "petal"
          "posy")
        (house "house" "home" "cottage" "cabin" "hut" "farmhouse" "playhouse" "treehouse" "tree house" "doghouse"
          "dog house" "birdhouse" "bird house" "mansion")
        (boat "boat" "ship" "sailboat" "sail boat" "tugboat" "tug boat" "rowboat" "row boat" "speedboat" "canoe"
          "ferry" "yacht" "pirate ship" "toy boat")
        (rainbow "rainbow" "rain bow" "double rainbow" "rainbow colors" "colorful" "roygbiv")
        (heart "heart" "love" "love you" "i love you" "valentine" "sweetheart" "love heart" "hug" "kiss" "xoxo")
        (music "music" "song" "tune" "melody" "music note" "note" "musical" "sing" "la la" "la la la")
        (cloud "cloud" "cloudy" "rain cloud" "raincloud" "storm cloud" "thundercloud" "fluffy cloud" "puffy cloud")
        (fish "fish" "fishy" "fishie" "goldfish" "gold fish" "baby fish" "minnow" "blub blub" "glub" "glub glub")
        (bird "bird" "birdie" "birdy" "baby bird" "bluebird" "bluejay" "blue jay" "robin" "sparrow" "tweet"
          "tweet tweet" "tweety" "chirp" "chirp chirp")
        (apple "apple" "red apple" "green apple" "crab apple" "crabapple" "apple core" "candy apple" "fruit")
        ;; Pets and farm animals
        (rabbit "rabbit" "bunny" "bunny rabbit" "baby bunny" "hare" "easter bunny" "hop hop")
        (mouse "mouse" "mousey" "mousie" "baby mouse" "squeak" "squeak squeak" "rat")
        (hamster "hamster" "hammy" "gerbil" "guinea pig" "baby hamster")
        (horse "horse" "horsey" "horsie" "pony" "foal" "colt" "mare" "neigh" "giddy up" "clip clop")
        (cow "cow" "moo" "moo cow" "moo moo" "calf" "bull" "cattle" "baby cow")
        (pig "pig" "piggy" "piglet" "oink" "oink oink" "hog" "baby pig")
        (sheep "sheep" "lamb" "baa" "baa baa" "black sheep" "baby sheep" "little lamb")
        (goat "goat" "billy goat" "kid goat" "baby goat" "maa")
        (chicken "chicken" "hen" "rooster" "cluck" "cluck cluck" "cock a doodle doo" "bawk")
        (chick "chick" "baby chick" "baby chicken" "chickie" "peep" "peep peep" "cheep" "cheep cheep")
        (duck "duck" "ducky" "duckie" "duckling" "quack" "quack quack" "rubber duck" "rubber ducky" "baby duck")
        (turtle "turtle" "tortoise" "sea turtle" "baby turtle" "box turtle")
        (frog "frog" "froggy" "toad" "tree frog" "bullfrog" "ribbit" "ribbit ribbit" "croak" "tadpole")
        ;; Wild animals
        (lion "lion" "lioness" "lion cub" "baby lion" "big cat")
        (tiger "tiger" "tiger cub" "baby tiger" "bengal tiger" "white tiger")
        (bear "bear" "bear cub" "brown bear" "grizzly" "grizzly bear" "black bear" "baby bear" "growl")
        (panda "panda" "panda bear" "baby panda" "giant panda")
        (koala "koala" "koala bear" "baby koala")
        (monkey "monkey" "chimp" "chimpanzee" "ape" "gorilla" "baby monkey" "ooh ooh aah aah")
        (elephant "elephant" "baby elephant" "ellie" "trunk" "mammoth")
        (giraffe "giraffe" "baby giraffe" "tall giraffe" "long neck")
        (zebra "zebra" "baby zebra" "stripey horse" "zebra stripes")
        (fox "fox" "foxy" "red fox" "baby fox" "fennec fox")
        (wolf "wolf" "wolf pup" "howl" "big bad wolf" "coyote")
        (deer "deer" "fawn" "reindeer" "stag" "buck" "elk")
        (owl "owl" "baby owl" "owlet" "hoot" "hoot hoot" "barn owl" "snowy owl")
        (penguin "penguin" "baby penguin" "emperor penguin" "waddle")
        (parrot "parrot" "macaw" "polly" "parakeet" "cockatoo" "polly want a cracker")
        (snake "snake" "hiss" "python" "cobra" "rattlesnake" "ssss")
        (crocodile "crocodile" "croc" "alligator" "gator" "baby alligator" "snap snap")
        (hedgehog "hedgehog" "hedgie" "porcupine" "baby hedgehog" "spiky")
        (squirrel "squirrel" "chipmunk" "baby squirrel" "acorn")
        ;; Sea animals
        (whale "whale" "blue whale" "baby whale" "humpback whale" "killer whale" "orca")
        (shark "shark" "baby shark" "great white" "great white shark" "hammerhead" "shark teeth")
        (octopus "octopus" "baby octopus" "squid" "tentacle" "giant squid")
        (crab "crab" "crabby" "hermit crab" "baby crab" "pinch pinch")
        (lobster "lobster" "crayfish" "crawfish" "crawdad")
        (jellyfish "jellyfish" "jelly fish" "baby jellyfish" "sea jelly")
        (starfish "starfish" "star fish" "sea star")
        (seahorse "seahorse" "sea horse" "baby seahorse")
        (shell "shell" "seashell" "sea shell" "clam" "scallop")
        ;; Bugs
        (bee "bee" "bumblebee" "bumble bee" "honeybee" "honey bee" "buzz" "buzz buzz" "wasp" "bzz")
        (butterfly "butterfly" "butter fly" "monarch" "monarch butterfly" "moth")
        (ladybug "ladybug" "lady bug" "ladybird" "bug" "beetle" "insect")
        (ant "ant" "red ant" "fire ant" "ant hill" "anthill")
        (spider "spider" "spidey" "tarantula" "web" "spider web" "spiderweb" "itsy bitsy spider" "daddy longlegs")
        (caterpillar "caterpillar" "inchworm" "hungry caterpillar" "fuzzy caterpillar")
        (snail "snail" "slug" "snail shell" "baby snail")
        (worm "worm" "wormy" "earthworm" "wiggle worm" "wiggly worm")
        ;; Other animals
        (unicorn "unicorn" "baby unicorn" "magic horse" "rainbow unicorn" "pegasus")
        (bat "bat" "baby bat" "vampire bat" "fruit bat")
        ;; Food and drinks
        (banana "banana" "banana peel" "bunch of bananas" "plantain")
        (strawberry "strawberry" "straw berry" "berry" "raspberry" "strawberry jam")
        (grapes "grape" "blueberry" "blue berry" "bunch of grapes" "raisin")
        (watermelon "watermelon" "water melon" "melon" "watermelon slice")
        (pear "pear" "green pear" "yellow pear")
        (lemon "lemon" "lemonade" "citrus")
        (cherry "cherry" "red cherry" "cherry pie")
        (carrot "carrot" "baby carrot" "carrot stick" "vegetable" "veggie")
        (corn "corn" "corn on the cob" "corn cob" "sweetcorn" "sweet corn" "cob")
        (tomato "tomato" "cherry tomato" "ketchup" "tomato sauce")
        (pumpkin "pumpkin" "jack o lantern" "halloween" "trick or treat" "squash")
        (mushroom "mushroom" "toadstool" "fungus" "shroom")
        (bread "bread" "toast" "loaf" "slice of bread" "bun" "bagel")
        (sandwich "sandwich" "cheese sandwich" "ham sandwich" "peanut butter and jelly" "grilled cheese" "lunch")
        (cheese "cheese" "cheesy" "swiss cheese" "cheddar" "mac and cheese")
        (egg "egg" "fried egg" "scrambled eggs" "omelet" "breakfast" "yolk")
        (pizza "pizza" "pepperoni" "pepperoni pizza" "cheese pizza" "pizza slice" "slice of pizza")
        (burger "burger" "hamburger" "cheeseburger" "veggie burger")
        (hot-dog "hot dog" "hotdog" "corn dog" "corndog" "sausage")
        (ice-cream "ice cream" "icecream" "ice cream cone" "cone" "gelato" "sundae")
        (cake "cake" "birthday" "birthday cake" "happy birthday" "birthday party" "party" "chocolate cake")
        (cupcake "cupcake" "cup cake" "muffin" "frosting" "icing")
        (cookie "cookie" "biscuit" "chocolate chip" "chocolate chip cookie" "oatmeal cookie" "cracker")
        (donut "donut" "doughnut" "donut hole" "sprinkles" "sprinkle donut")
        (candy "candy" "sweets" "sweetie" "treat" "caramel" "taffy")
        (lollipop "lollipop" "lolly" "lollypop" "sucker" "lollie")
        (popcorn "popcorn" "pop corn" "popped corn" "movie snack")
        (pancakes "pancake" "syrup" "maple syrup" "flapjack" "waffle")
        (soup "soup" "bowl" "bowl of soup" "stew" "chicken soup" "tomato soup" "porridge")
        (milk "milk" "carton of milk" "glass of milk" "milk bottle" "bottle of milk")
        (juice "juice" "orange juice" "apple juice" "juice box" "smoothie" "drink" "soda")
        ;; Vehicles
        (car "car" "race car" "racecar" "sports car" "taxi" "vroom" "vroom vroom" "beep beep" "auto" "automobile"
          "police car" "honk")
        (truck "truck" "big truck" "dump truck" "lorry" "delivery truck" "garbage truck" "semi truck" "van"
          "pickup truck")
        (fire-truck "fire truck" "firetruck" "fire engine" "ladder truck" "nee naw")
        (bus "bus" "school bus" "double decker bus" "wheels on the bus" "minibus")
        (train "train" "choo choo" "choo choo train" "steam train" "toot toot" "railroad" "locomotive")
        (plane "plane" "airplane" "aeroplane" "jet" "jet plane" "airport" "aircraft")
        (helicopter "helicopter" "chopper" "heli" "whirlybird")
        (bike "bike" "bicycle" "tricycle" "trike" "two wheeler" "motorbike")
        (tractor "tractor" "digger" "bulldozer" "excavator" "farm tractor")
        (balloon-ride "hot air balloon" "air balloon" "balloon ride")
        (submarine "submarine" "sub" "yellow submarine" "under water" "periscope")
        ;; Home and furniture
        (bed "bed" "bedtime" "bedroom" "sleep" "sleepy" "nap" "night night" "pillow" "blanket" "bunk bed")
        (chair "chair" "seat" "stool" "high chair" "highchair" "rocking chair")
        (couch "couch" "sofa" "armchair" "arm chair" "living room")
        (table "table" "desk" "kitchen table" "dinner table" "tea table")
        (lamp "lamp" "light" "night light" "nightlight" "lampshade")
        (clock "clock" "alarm clock" "tick tock" "watch" "o clock" "what time is it" "timer")
        (door "door" "front door" "knock knock" "door knob" "doorknob" "back door")
        (window "window" "window sill" "windowsill" "window pane")
        (bath "bath" "bathtub" "bath tub" "tub" "bath time" "bathtime" "bubble bath" "bathroom")
        (toilet "toilet" "potty" "pee" "poop" "pee pee" "poo" "potty time" "flush")
        (cup "cup" "mug" "cocoa" "hot chocolate" "hot cocoa" "tea" "coffee" "teacup" "tea cup")
        (spoon "spoon" "fork" "fork and spoon" "spoon and fork" "silverware" "cutlery")
        (pot "pot" "cooking pot" "saucepan" "stew pot" "kitchen" "cooking")
        (key "key" "house key" "car key" "golden key")
        (phone "phone" "telephone" "cell phone" "cellphone" "mobile phone" "ring ring")
        (computer "computer" "laptop" "keyboard" "screen" "pc")
        (tv "tv" "television" "telly" "cartoon" "movie" "t v")
        (box "box" "cardboard box" "big box" "toy box" "toybox" "package")
        (candle "candle" "candlestick" "candle light" "candlelight" "wax")
        (soap "soap" "soapy" "bubble" "bar of soap" "wash hands" "suds")
        ;; Clothes
        (hat "hat" "top hat" "magic hat" "tall hat" "black hat")
        (cap "cap" "baseball cap" "baseball hat" "ball cap" "blue cap")
        (shirt "shirt" "t shirt" "tshirt" "t-shirt" "tee shirt" "striped shirt" "sweater")
        (pants "pants" "jeans" "trousers" "leggings" "blue jeans")
        (dress "dress" "skirt" "gown" "party dress" "purple dress")
        (sock "sock" "stocking" "stripey sock" "stinky sock")
        (shoe "shoe" "sneaker" "tennis shoe" "running shoe" "shoelace")
        (boot "boot" "rain boot" "rainboot" "wellies" "snow boot" "puddle boot")
        (mitten "mitten" "glove" "mitt" "snow glove" "winter glove")
        (scarf "scarf" "winter scarf" "warm scarf")
        (glasses "glasses" "sunglasses" "sun glasses" "spectacles" "eyeglasses" "goggles")
        (crown "crown" "tiara" "golden crown" "gold crown")
        (ring "ring" "diamond ring" "wedding ring" "jewel" "jewelry")
        (umbrella "umbrella" "parasol" "brolly" "rain umbrella")
        ;; Body and face
        (face "face" "head" "smile" "happy face" "smiley face" "hair" "neck" "chin")
        (eye "eye" "eyeball" "eyelash" "eye lash" "eyelid" "blue eye" "blink" "peekaboo")
        (nose "nose" "nostril" "big nose" "sniff" "sniff sniff" "achoo" "sneeze")
        (mouth "mouth" "lip" "big mouth" "tongue")
        (ear "ear" "earlobe" "ear lobe" "listen")
        (hand "hand" "finger" "thumb" "palm" "high five" "wave" "bye bye" "clap")
        (foot "foot" "toe" "big toe" "footprint" "bare foot" "tippy toe")
        (tooth "tooth" "baby tooth" "wiggly tooth" "loose tooth" "tooth fairy" "toothy")
        (bone "bone" "dog bone" "skeleton bone" "dinosaur bone")
        ;; Family and people
        (baby "baby" "baby boy" "baby girl" "newborn" "waah" "goo goo" "ga ga")
        (boy "boy" "brother" "big brother" "little brother" "little boy" "son")
        (girl "girl" "sister" "big sister" "little sister" "little girl" "daughter")
        (mom "mom" "mommy" "mama" "mum" "mummy" "mother" "momma" "mamma")
        (dad "dad" "daddy" "dada" "papa" "father" "pop" "poppa")
        (grandma "grandma" "granny" "nana" "grandmother" "gran" "nanna" "grammy" "oma" "abuela")
        (grandpa "grandpa" "grandfather" "granddad" "gramps" "grampa" "opa" "abuelo" "granddaddy")
        (family "family" "my family" "parents" "mom and dad" "mommy and daddy")
        (friends "friend" "best friend" "person" "buddy" "pal" "bff")
        (doctor "doctor" "nurse" "dentist" "vet" "check up" "checkup" "hospital")
        (firefighter "firefighter" "fire fighter" "fire crew" "fire rescue")
        (builder "builder" "construction worker" "hard hat" "construction")
        (chef "chef" "cook" "baker" "chef hat")
        (farmer "farmer" "gardener" "straw hat")
        (royal "king" "queen" "prince" "princess" "king and queen" "royal" "prince and princess")
        (pirate "pirate" "arr" "arrr" "ahoy" "pirate captain" "yo ho ho" "shiver me timbers")
        (astronaut "astronaut" "space man" "spaceman" "space suit" "spacesuit" "space helmet")
        (ghost "ghost" "boo" "spooky" "ghostie" "halloween ghost")
        (dragon "dragon" "baby dragon" "green dragon" "fire breathing dragon")
        (monster "monster" "silly monster" "cyclops" "alien" "purple monster")
        ;; Toys and play
        (ball "ball" "beach ball" "beachball" "bouncy ball" "big ball" "bounce")
        (balloon "balloon" "red balloon" "party balloon" "birthday balloon")
        (teddy "teddy bear" "teddy" "stuffed animal" "stuffie" "stuffy" "cuddly toy")
        (blocks "block" "building blocks" "toy" "wooden blocks")
        (kite "kite" "fly a kite" "red kite" "kite string")
        (robot "robot" "beep boop" "bleep bloop" "toy robot" "android")
        (present "present" "gift" "birthday present" "christmas present" "surprise" "christmas gift")
        (puzzle "puzzle" "jigsaw" "jigsaw puzzle" "puzzle piece")
        (slide "slide" "playground" "big slide" "water slide" "wheee")
        (swing "swing" "swing set" "swingset" "tire swing")
        ;; Weather and sky
        (rain "rain" "rainy" "raindrop" "rain drop" "rainy day" "drizzle" "pitter patter")
        (lightning "lightning" "thunder" "thunderstorm" "storm" "stormy" "lightning bolt" "thunder storm")
        (snow "snow" "snowflake" "snow flake" "snowy" "ice" "icy" "winter" "snowy day")
        (snowman "snowman" "snow man" "frosty" "snow person" "build a snowman")
        (wind "wind" "windy" "whoosh" "breeze" "breezy" "windy day" "tornado")
        ;; Nature
        (cactus "cactus" "desert" "prickly" "prickly pear")
        (mountain "mountain" "hill" "mountain top" "snowy mountain")
        (volcano "volcano" "lava" "eruption" "erupt" "magma")
        (fire "fire" "campfire" "camp fire" "bonfire" "flame" "fireplace" "fire place")
        (water "water" "drop" "water drop" "waterdrop" "drip" "drip drop" "drip drip" "tear" "teardrop")
        (rock "rock" "stone" "boulder" "pebble" "big rock")
        (earth "earth" "world" "planet earth" "our planet")
        (planet "planet" "saturn" "jupiter" "mars" "space" "outer space" "solar system")
        (grass "grass" "grassy" "lawn" "meadow" "green grass")
        (beach "beach" "seaside" "sand" "ocean" "sea" "sandcastle" "sand castle" "sandy" "island")
        ;; Places
        (barn "barn" "red barn" "barnyard" "barn door")
        (castle "castle" "palace" "fort" "fortress" "tower")
        (school "school" "preschool" "kindergarten" "classroom" "schoolhouse" "school house")
        (store "store" "shop" "market" "supermarket" "grocery store" "toy store" "bakery")
        (city "city" "town" "building" "skyscraper" "downtown")
        (bridge "bridge" "london bridge" "big bridge")
        (lighthouse "lighthouse" "light house" "beacon" "light tower")
        (tent "tent" "camping" "camp" "teepee" "tepee" "circus tent")
        (road "road" "street" "highway" "path" "driveway")
        (farm "farm" "farmyard" "farm yard" "old macdonald" "old macdonalds farm")
        ;; Instruments
        (drum "drum" "boom boom" "drumstick" "drum stick" "ba dum" "bongo")
        (guitar "guitar" "ukulele" "electric guitar" "banjo" "strum")
        (piano "piano" "piano keys" "grand piano" "organ" "plink plonk")
        (trumpet "trumpet" "horn" "bugle" "trombone" "tuba" "toot")
        (violin "violin" "fiddle" "cello" "viola")
        (bell "bell" "jingle bell" "ding dong" "jingle" "ding ding" "ding a ling")
        ;; Tools and school things
        (book "book" "story" "storybook" "story book" "read" "reading" "picture book" "library" "page")
        (pencil "pencil" "colored pencil" "sharp pencil" "eraser" "pen")
        (crayon "crayon" "red crayon" "coloring" "wax crayon" "marker")
        (paintbrush "paintbrush" "paint brush" "paint" "painting" "painter" "art")
        (scissors "scissors" "safety scissors" "snip" "snip snip")
        (hammer "hammer" "bang bang" "toy hammer" "tool" "mallet")
        (saw "saw" "hand saw" "handsaw" "chainsaw")
        (magnet "magnet" "magnetic" "horseshoe magnet")
        (broom "broom" "broomstick" "sweep" "broom stick" "witch broom")
        (ladder "ladder" "step ladder" "stepladder" "climb" "tall ladder")
        (backpack "backpack" "back pack" "school bag" "schoolbag" "book bag" "bookbag" "knapsack")
        (globe "globe" "world globe" "spinning globe")
        (map "map" "treasure map" "treasure" "x marks the spot" "pirate map")
        ;; Shapes
        (circle "circle" "round" "blue circle" "dot" "big circle")
        (square "square" "red square" "big square")
        (triangle "triangle" "green triangle" "big triangle")
        (rectangle "rectangle" "oblong" "purple rectangle")
        (diamond "diamond" "rhombus" "gem" "kite shape")
        (oval "oval" "ellipse" "egg shape")
        ;; Colors
        (red "red" "scarlet" "crimson" "ruby" "ruby red" "dark red" "bright red" "reddish")
        (blue "blue" "navy" "navy blue" "sky blue" "light blue" "dark blue" "baby blue" "bluish")
        (green "green" "lime" "lime green" "light green" "dark green" "emerald" "olive" "greenish")
        (yellow "yellow" "gold" "golden" "light yellow" "bright yellow" "dark yellow" "lemon yellow" "yellowish")
        (purple "purple" "violet" "lavender" "lilac" "light purple" "dark purple" "purplish")
        (teal "teal" "turquoise" "aqua" "aquamarine" "cyan" "blue green")
        (orange "orange" "tangerine" "light orange" "dark orange" "bright orange" "pumpkin orange")
        (pink "pink" "hot pink" "light pink" "dark pink" "bright pink" "magenta" "fuchsia" "pinkish")))

    ;; Words with no picture yet. They are never "corrected" to one above, as mouse would be to house. Names of two words
    ;; keep a word inside them from being drawn: a hot dog is not a dog.
    (define play-other-words
      '(
        ;; Animals
        "goose" "turkey" "eagle" "swan" "crow" "moose" "kangaroo" "hippo" "rhino" "camel" "llama" "donkey" "raccoon"
        "skunk" "badger" "beaver" "otter" "seal" "dolphin" "lizard" "fly" "cricket" "mole" "boa" "dingo" "goldfinch"
        "animal" "zoo"
        ;; Names of two words, and names with a picture's name inside
        "prairie dog" "catfish" "cat fish" "dogfish" "dog fish" "dog food" "cat food" "polar bear" "sea lion"
        "blackbird" "black bird" "redbird" "pineapple" "pine apple" "pinecone" "pine cone" "applesauce"
        "apple sauce" "apple pie" "fish stick" "fish tank" "fish bowl" "peanut butter" "sunscreen" "sunburn"
        "flowerpot" "flower pot" "music box" "greenhouse" "green house" "fire house" "dollhouse" "doll house"
        "rock star" "heart attack" "bluefish"
        ;; People and the body
        "man" "woman" "child" "knight" "fairy" "witch" "clown" "teacher" "police" "arm" "leg" "knee" "tummy" "belly"
        "butt" "skin" "brain"
        ;; Food
        "food" "butter" "meat" "ham" "bacon" "pasta" "noodle" "salad" "rice" "bean" "pea" "potato" "onion" "pepper"
        "pickle" "broccoli" "peach" "plum" "coconut" "mango" "radish" "olives" "turnip" "nut" "pie" "chocolate"
        "cereal" "honey" "jam" "jelly" "sugar" "salt" "chip" "gum" "popsicle" "snack" "dinner"
        ;; Things
        "scooter" "wagon" "ambulance" "raft" "wheel" "engine" "doll" "puppet" "game" "whistle" "paper" "glue" "tape"
        "bag" "basket" "bucket" "plate" "knife" "pan" "bottle" "radio" "wall" "floor" "roof" "room" "sink" "towel"
        "stair" "stairs" "garden" "yard" "fence" "park" "shorts" "coat" "jacket" "belt" "button" "zipper" "pajamas"
        "pocket" "racket" "rocker" "locket" "bracket" "carpet" "scale" "lock" "necklace" "flag" "money" "coin"
        "brush" "comb" "mop" "nail" "rope" "string" "stick" "chalk" "hose" "pipe" "sword" "wand" "net" "mine"
        "arrow" "ink" "pin" "pump"
        ;; Outside
        "sky" "mud" "dirt" "ground" "land" "river" "lake" "pond" "cave" "jungle" "sunken" "fog" "foggy" "night"
        "day" "morning" "spring" "summer" "fall" "smoke" "wood" "log" "root" "seed" "bush" "vine" "reed" "loam"
        ;; Colors and sizes
        "color" "black" "white" "brown" "gray" "grey" "silver" "tan" "big" "little" "small" "tiny" "huge" "tall"
        "short" "long" "fat" "thin"
        ;; Everyday words that are close to one above, or look like a slip in one
        "able" "ace" "act" "add" "adder" "afoot" "age" "agenda" "ago" "ahead" "air" "alive" "all" "alms" "always"
        "amp" "and" "ante" "any" "anyway" "apply" "are" "ark" "arose" "arrange" "arty" "ask" "ate" "aunt" "axis"
        "babe" "back" "bad" "bait" "bake" "balm" "ban" "band" "banker" "bar" "bard" "baron" "base" "batch" "bate"
        "bathe" "bawl" "bay" "bead" "beard" "beat" "beech" "beef" "been" "beep" "beer" "beet" "bellows" "bend"
        "beside" "bid" "biddy" "bill" "bingo" "bite" "bitten" "blank" "blend" "blew" "bloat" "bluer" "blush" "boar"
        "boast" "body" "bold" "bolder" "bolt" "bony" "boob" "boom" "boon" "boost" "booth" "bored" "born" "borne"
        "both" "bother" "bottom" "bouncy" "bout" "bow" "bowel" "bowler" "brad" "bran" "brat" "bred" "breed" "bride"
        "bring" "broad" "brook" "brunch" "bubbly" "buff" "bulge" "bully" "bunch" "bung" "bunk" "bunt" "buoy" "burn"
        "burr" "bust" "busy" "but" "butler" "buzzy" "cab" "caker" "call" "calm" "came" "can" "cane" "cannot" "cape"
        "card" "care" "carp" "cart" "carton" "case" "cast" "catcher" "celery" "cell" "chai" "chain" "champ" "chap"
        "char" "chariot" "chat" "cheap" "check" "chief" "chill" "china" "chirpy" "choir" "choosy" "chop" "chose"
        "chow" "chuck" "chug" "cite" "clack" "clad" "claim" "clamp" "clasp" "click" "clip" "clips" "clone" "close"
        "clot" "clove" "coach" "coal" "cock" "coke" "cold" "con" "condor" "coping" "copper" "cost" "cot" "could"
        "cramp" "crater" "creak" "crescent" "crib" "crochet" "crocket" "crook" "cross" "crouch" "cub" "cud" "curry"
        "cut" "cutter" "dagger" "dance" "dark" "darn" "dart" "dazzle" "dead" "dear" "deck" "deep" "dessert" "dice"
        "dig" "din" "dine" "dip" "dirty" "dish" "disk" "dive" "divider" "dock" "doggone" "dolly" "done" "doodle"
        "doodles" "dour" "drag" "drain" "drank" "draw" "dread" "dream" "drench" "dressy" "droop" "drunk" "dry" "dug"
        "dull" "each" "earn" "earthy" "easter" "eat" "eating" "eighty" "elegant" "end" "era" "erase" "factor" "fairly"
        "fake" "fame" "fan" "far" "fare" "farther" "fast" "faster" "fasting" "fear" "feather" "fell" "fiddler" "fig"
        "find" "finer" "finish" "finished" "fir" "fired" "firm" "fishing" "fist" "fizz" "flash" "flea" "flesh"
        "flight" "flip" "floater" "flopper" "florist" "flow" "fluffy" "foil" "folder" "follow" "follower" "fool"
        "footing" "footrest" "for" "fore" "forecast" "foresee" "form" "forth" "forty" "foul" "fowl" "freezer" "fried"
        "fries" "fringed" "frisky" "frizzy" "frock" "frost" "froze" "fruity" "fun" "funny" "furry" "further" "fuzz"
        "fuzzy" "gallon" "gallop" "gaping" "gave" "gear" "germ" "get" "giggle" "gild" "give" "glad" "glib" "gloat"
        "globs" "glow" "goblin" "god" "good" "got" "grade" "grain" "grammar" "grand" "grant" "greedy" "grin" "gripe"
        "groan" "grow" "grown" "gruff" "grumpy" "had" "hall" "halt" "handled" "handy" "hank" "happy" "hard" "hart"
        "hate" "have" "heap" "hear" "heard" "hearty" "heat" "heater" "hedge" "heed" "heir" "hello" "help" "herald"
        "here" "hewn" "hick" "hide" "high" "hilly" "him" "hinder" "hip" "hire" "his" "hit" "hockey" "hoe" "hold"
        "holder" "hole" "homer" "hood" "hop" "hopping" "host" "hot" "how" "hull" "hum" "hundred" "hung" "hunger"
        "hunk" "hunt" "hunter" "hurry" "hurt" "hush" "iced" "icicle" "ilk" "ill" "inset" "inside" "inspect" "ions"
        "irate" "its" "jest" "juicy" "jump" "just" "kettle" "kick" "kicker" "kilt" "kin" "kind" "kindle" "kissy" "kit"
        "knit" "knitted" "know" "lab" "lame" "lane" "lap" "late" "laugh" "law" "leafy" "learn" "leash" "leather"
        "left" "lender" "let" "lice" "lick" "lie" "like" "limb" "limp" "line" "linen" "link" "lisp" "list" "live"
        "load" "lobe" "loft" "look" "loom" "loon" "loose" "lose" "lost" "loud" "loved" "lover" "low" "lower" "luck"
        "lump" "lunar" "lunchbox" "lush" "macaroon" "made" "make" "maker" "mall" "mammal" "mane" "many" "maple"
        "march" "mark" "maroon" "marsh" "mash" "master" "math" "mean" "measure" "mellow" "melt" "mere" "mess" "met"
        "mile" "milky" "mind" "mire" "mister" "moan" "monsoon" "month" "mood" "moody" "moor" "more" "moron" "most"
        "mousse" "mouthed" "move" "mow" "much" "muffler" "multiple" "musician" "mutton" "myth" "nanny" "nasty" "nave"
        "nay" "near" "new" "nice" "nip" "nod" "noise" "none" "noon" "nosy" "not" "noted" "now" "oar" "oat" "oats"
        "oddish" "odor" "off" "old" "olden" "oops" "oozy" "opal" "open" "orang" "other" "ouch" "ounce" "our" "out"
        "outage" "over" "owe" "own" "oyster" "pace" "pack" "paged" "pail" "pain" "pale" "pampas" "pane" "pant"
        "panther" "papal" "par" "parent" "part" "passes" "pat" "patch" "patter" "pay" "peak" "pearl" "pebbly" "peddle"
        "peek" "peel" "peer" "pent" "peppy" "pet" "petty" "phony" "pick" "pike" "pile" "pillar" "pined" "ping" "pinky"
        "pinned" "pint" "piper" "pit" "pity" "place" "plan" "plant" "planter" "play" "please" "plop" "plot" "plush"
        "poach" "poet" "point" "pointer" "poke" "poky" "pole" "poll" "polo" "pooh" "pool" "poor" "pope" "poppy" "port"
        "pose" "posey" "post" "poster" "potion" "pouch" "pounce" "pour" "pout" "prance" "prank" "preset" "press"
        "price" "prickle" "printer" "prints" "prison" "private" "props" "prose" "prune" "publish" "puck" "pull" "pulp"
        "pun" "punish" "punk" "pure" "purpose" "purrfect" "purse" "pus" "push" "put" "putty" "quick" "quiet" "racing"
        "rack" "raff" "rag" "rail" "raining" "ran" "ranch" "range" "rant" "rap" "rapture" "rate" "rather" "rattler"
        "raving" "raw" "reactor" "ready" "real" "reap" "rear" "reef" "rein" "reins" "relish" "render" "rends" "rent"
        "rest" "rich" "ride" "ridge" "riding" "rig" "right" "rink" "rip" "rise" "roam" "roaster" "robe" "rocking"
        "rocky" "rod" "rode" "roe" "roll" "rooted" "rosy" "rouse" "rub" "rugby" "ruin" "ruins" "rule" "rum" "run"
        "rung" "rungs" "runny" "ruse" "rust" "sack" "sad" "safe" "said" "sail" "sake" "sang" "sap" "sat" "satin" "say"
        "scamp" "scar" "scarce" "scared" "scat" "scone" "score" "scorn" "screech" "seam" "seams" "sear" "see" "seep"
        "seeps" "sell" "send" "set" "settle" "sew" "sewing" "shake" "shall" "share" "sharp" "she" "sheet" "shin"
        "shirtless" "shock" "shone" "shoot" "shopper" "shore" "shorn" "shot" "should" "shoulder" "shove" "showboat"
        "shrimp" "shun" "shut" "shy" "sick" "sicken" "side" "sign" "silly" "sin" "singe" "sip" "sit" "skate" "skip"
        "skit" "slam" "slap" "slaw" "sleeper" "sleepily" "slid" "slight" "slime" "slimy" "sling" "slip" "slow" "slung"
        "smaller" "smart" "smell" "smiled" "smitten" "smock" "smooch" "smooth" "smother" "smug" "snap" "sneaky"
        "sneezed" "snooze" "snort" "snub" "soak" "soccer" "sod" "soft" "some" "soon" "soothe" "sore" "sorrow" "sorry"
        "sour" "sow" "spaced" "spear" "speedy" "spice" "spicy" "spike" "spin" "spine" "spinner" "splash" "spook"
        "spot" "spun" "spunk" "spunky" "squad" "squeaky" "squeeze" "squire" "squish" "stable" "stage" "stand"
        "starchy" "stare" "stark" "start" "started" "startle" "stay" "steal" "steam" "stem" "step" "sticker" "sting"
        "stinger" "stir" "stock" "stocks" "stony" "stop" "stored" "stork" "straight" "strait" "strange" "strike"
        "strong" "stub" "stuck" "stuff" "stuffed" "stun" "suck" "suit" "sunday" "sundries" "sung" "sunk" "sunlit"
        "sunspot" "super" "surprised" "sweat" "sweet" "sweeter" "swim" "swung" "tag" "tail" "tale" "talk" "tally"
        "tap" "tar" "tarry" "tart" "taste" "tax" "teach" "teahouse" "teak" "team" "tease" "tee" "teeny" "tell"
        "tender" "than" "thank" "that" "the" "them" "then" "there" "they" "thing" "think" "this" "thorn" "thorns"
        "threat" "throw" "thug" "ticking" "tickle" "tidy" "tie" "tier" "tight" "timber" "time" "tin" "tingle" "tinkle"
        "tint" "tip" "tired" "toasty" "toil" "ton" "tone" "tons" "too" "top" "topcoat" "topper" "tore" "toss" "tots"
        "touch" "track" "traitor" "trap" "tray" "tread" "treaty" "trick" "trigger" "trinket" "trip" "trolley"
        "trouser" "trucker" "true" "truth" "try" "tubby" "tube" "tuck" "tug" "tummies" "tuna" "tuned" "tuner" "turn"
        "twang" "tweeter" "tweezers" "twig" "twin" "twinge" "twist" "twister" "ugly" "uncle" "unicycle" "unison"
        "unripe" "unset" "up" "uprise" "use" "vain" "vampire" "vase" "vent" "very" "vest" "veto" "vibrate" "vice"
        "villain" "violate" "violent" "violist" "voice" "volcanic" "waddled" "wag" "wait" "waiter" "waiting" "wake"
        "walk" "wander" "want" "warm" "wart" "was" "wash" "watcher" "watery" "watt" "waved" "waver" "wavy" "waxy"
        "way" "weaker" "wear" "weather" "weave" "weep" "weeps" "wend" "wet" "wetter" "what" "wheat" "whee" "when"
        "where" "while" "whip" "who" "whole" "why" "wide" "widows" "wiggle" "wild" "wilder" "win" "wing" "wings"
        "wink" "winners" "wise" "wish" "wisp" "wives" "woo" "wool" "word" "work" "wow" "wrangle" "wrap" "wring"
        "write" "written" "wrong" "year" "yell" "yes" "yet" "you" "young" "your" "yowl" "yucky" "yum" "yummy" "zing"
        "zoom"))

    ;; (one . many), for plurals that do not follow the rules.
    (define play-odd-plurals
      '(("fish" . "fish") ("music" . "music") ("woods" . "woods") ("sheep" . "sheep") ("deer" . "deer") ("moose" . "moose")
        ("mouse" . "mice") ("goose" . "geese") ("foot" . "feet") ("tooth" . "teeth") ("child" . "children")
        ("person" . "people") ("man" . "men") ("woman" . "women") ("snowman" . "snowmen") ("leaf" . "leaves")
        ("wolf" . "wolves") ("potato" . "potatoes") ("tomato" . "tomatoes") ("volcano" . "volcanoes")
        ("loaf" . "loaves") ("calf" . "calves") ("scarf" . "scarves") ("cactus" . "cacti")))

    ;; Everything known, as (word . picture), with #f for no picture.
    (define play-vocabulary
      (append (apply append
                     (map (lambda (group) (map (lambda (word) (cons word (car group))) (cdr group))) play-picture-words))
              (map (lambda (word) (cons word #f)) play-other-words)))))
