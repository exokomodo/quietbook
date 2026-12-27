;;; (quietbook play-words) — the words the Play room knows. To teach it one, add it to a list here, in lowercase.
;;; Each word goes in one list only. Plurals that follow the rules, such as "kitties", are understood without an entry.
(define-library (quietbook play-words)
  (export play-picture-words play-other-words play-odd-plurals play-vocabulary)
  (import (scheme base))
  (begin
    ;; (picture word ...). Each picture is a name in `drawings` in (quietbook room-play). A color is a paint splash.
    (define play-picture-words
      '((sun "sun" "sunny" "sunshine" "sunlight" "sunrise" "sunset" "sunbeam")
        (moon "moon" "moonlight" "moonbeam" "full moon" "half moon" "crescent moon" "luna")
        (star "star" "starry" "starlight" "twinkle" "twinkle twinkle" "little star" "shooting star" "gold star" "superstar")
        (cat "cat" "kitty" "kitten" "kitty cat" "kittycat" "pussycat" "tomcat" "tabby" "meow" "meow meow" "mew" "purr")
        (dog "dog" "puppy" "doggy" "doggie" "pup" "puppy dog" "doggy dog" "pooch" "hound" "poodle" "beagle" "mutt"
             "sheepdog" "sheep dog" "wiener dog" "woof" "woof woof" "bow wow" "arf" "ruff" "bark")
        (dino "dino" "dinosaur" "t rex" "t-rex" "trex" "tyrannosaurus" "tyrannosaurus rex" "raptor" "triceratops"
              "stegosaurus" "brontosaurus" "baby dino" "rawr" "roar")
        (rocket "rocket" "rocket ship" "rocketship" "spaceship" "space ship" "spacecraft" "space shuttle" "blast off"
                "blastoff")
        (tree "tree" "pine" "pine tree" "oak" "oak tree" "palm tree" "apple tree" "christmas tree" "evergreen" "treetop"
              "leaf" "branch" "woods" "forest")
        (flower "flower" "rose" "daisy" "tulip" "sunflower" "lily" "dandelion" "buttercup" "blossom" "bloom" "petal" "posy")
        (house "house" "home" "cottage" "cabin" "hut" "farmhouse" "playhouse" "treehouse" "tree house" "doghouse"
               "dog house" "birdhouse" "bird house" "mansion")
        (boat "boat" "ship" "sailboat" "sail boat" "tugboat" "tug boat" "rowboat" "row boat" "speedboat" "canoe" "ferry"
              "yacht" "pirate ship" "toy boat")
        (rainbow "rainbow" "rain bow" "double rainbow" "rainbow colors" "colorful" "roygbiv")
        (heart "heart" "love" "love you" "i love you" "valentine" "sweetheart" "love heart" "hug" "kiss" "xoxo")
        (music "music" "song" "tune" "melody" "music note" "note" "musical" "sing" "la la" "la la la")
        (cloud "cloud" "cloudy" "rain cloud" "raincloud" "storm cloud" "thundercloud" "fluffy cloud" "puffy cloud")
        (fish "fish" "fishy" "fishie" "goldfish" "gold fish" "baby fish" "minnow" "blub blub" "glub" "glub glub")
        (bird "bird" "birdie" "birdy" "baby bird" "bluebird" "bluejay" "blue jay" "robin" "sparrow" "tweet" "tweet tweet"
              "tweety" "chirp" "chirp chirp")
        (apple "apple" "red apple" "green apple" "crab apple" "crabapple" "apple core" "candy apple" "fruit")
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
        "mouse" "horse" "goat" "cow" "pig" "sheep" "chicken" "hen" "rooster" "duck" "goose" "turkey" "owl" "eagle"
        "parrot" "penguin" "swan" "crow" "lion" "tiger" "bear" "wolf" "fox" "deer" "moose" "elephant" "giraffe"
        "zebra" "monkey" "gorilla" "kangaroo" "koala" "panda" "hippo" "rhino" "camel" "llama" "donkey" "pony"
        "unicorn" "dragon" "monster" "rabbit" "bunny" "hamster" "squirrel" "raccoon" "skunk" "hedgehog" "badger"
        "beaver" "otter" "seal" "whale" "dolphin" "shark" "octopus" "squid" "crab" "lobster" "turtle" "tortoise"
        "frog" "toad" "snake" "lizard" "crocodile" "alligator" "bug" "bee" "ant" "fly" "spider" "butterfly"
        "caterpillar" "ladybug" "worm" "snail" "slug" "beetle" "cricket" "bat" "rat" "mole" "boa" "dingo" "clam"
        "goldfinch" "animal" "zoo" "moo" "oink" "quack" "baa" "neigh"
        ;; Names of two words, and names with a picture's name inside
        "hot dog" "hotdog" "corn dog" "corndog" "prairie dog" "catfish" "cat fish" "dogfish" "dog fish" "dog food"
        "cat food" "starfish" "star fish" "sea star" "jellyfish" "jelly fish" "seahorse" "sea horse" "butter fly"
        "lady bug" "teddy bear" "polar bear" "guinea pig" "tree frog" "sea lion" "blueberry" "blue berry" "blackbird"
        "black bird" "redbird" "pineapple" "pine apple" "pinecone" "pine cone" "applesauce" "apple sauce"
        "apple juice" "apple pie" "orange juice" "fish stick" "fish tank" "fish bowl" "ice cream" "peanut butter"
        "fire truck" "race car" "sunglasses" "sun glasses" "sunscreen" "sunburn" "flowerpot" "flower pot" "music box"
        "greenhouse" "green house" "lighthouse" "light house" "fire house" "dollhouse" "doll house" "rock star"
        "heart attack" "bluefish"
        ;; People and the body
        "mom" "mommy" "mama" "dad" "daddy" "papa" "baby" "grandma" "grandpa" "granny" "nana" "brother" "sister" "boy"
        "girl" "friend" "family" "man" "woman" "child" "person" "people" "king" "queen" "prince" "princess" "knight"
        "pirate" "fairy" "witch" "ghost" "robot" "clown" "doctor" "nurse" "teacher" "farmer" "firefighter" "police"
        "head" "face" "hair" "eye" "ear" "nose" "mouth" "tooth" "tongue" "neck" "arm" "hand" "finger" "thumb" "leg"
        "knee" "foot" "toe" "chin" "lip" "tummy" "belly" "butt" "skin" "bone" "brain" "snowman"
        ;; Food
        "food" "milk" "water" "juice" "bread" "toast" "butter" "cheese" "egg" "meat" "ham" "bacon" "pizza" "pasta"
        "noodle" "soup" "sandwich" "salad" "rice" "bean" "pea" "corn" "carrot" "potato" "tomato" "onion" "pepper"
        "pumpkin" "pickle" "broccoli" "banana" "grape" "lemon" "peach" "pear" "plum" "cherry" "berry" "strawberry"
        "raspberry" "melon" "watermelon" "coconut" "mango" "radish" "olives" "turnip" "nut" "cake" "cookie" "candy"
        "pie" "muffin" "cupcake" "donut" "doughnut" "chocolate" "popcorn" "cereal" "pancake" "waffle" "honey" "jam"
        "jelly" "sugar" "salt" "chip" "gum" "lollipop" "popsicle" "snack" "lunch" "dinner" "breakfast"
        ;; Things
        "car" "truck" "bus" "van" "train" "plane" "airplane" "jet" "helicopter" "bike" "bicycle" "tricycle" "scooter"
        "wagon" "tractor" "digger" "taxi" "ambulance" "raft" "submarine" "road" "street" "bridge" "wheel" "engine"
        "toy" "ball" "balloon" "doll" "puppet" "puzzle" "block" "blocks" "game" "kite" "swing" "slide" "drum" "guitar"
        "piano" "violin" "trumpet" "bell" "horn" "whistle" "book" "pen" "pencil" "crayon" "paint" "paper" "scissors"
        "glue" "tape" "box" "bag" "basket" "bucket" "cup" "bowl" "plate" "fork" "spoon" "knife" "pot" "pan" "bottle"
        "table" "chair" "couch" "bed" "pillow" "blanket" "lamp" "light" "candle" "clock" "watch" "phone" "computer"
        "radio" "door" "window" "wall" "floor" "roof" "room" "kitchen" "bathroom" "bath" "tub" "sink" "soap" "towel"
        "toilet" "potty" "stair" "stairs" "garden" "yard" "fence" "barn" "farm" "park" "school" "store" "shop" "hat"
        "cap" "shirt" "pants" "shorts" "dress" "skirt" "coat" "jacket" "sock" "shoe" "boot" "glove" "mitten" "scarf"
        "belt" "button" "zipper" "pajamas" "pocket" "racket" "rocker" "locket" "bracket" "carpet" "scale" "key" "lock"
        "ring" "crown" "necklace" "flag" "map" "money" "coin" "present" "gift" "broom" "brush" "comb" "mop" "hammer"
        "nail" "saw" "rope" "string" "stick" "chalk" "hose" "pipe" "tent" "sword" "wand" "net" "mine" "arrow" "ink"
        "pin" "pump"
        ;; Outside
        "sky" "sand" "rock" "stone" "mud" "dirt" "grass" "ground" "land" "hill" "mountain" "volcano" "river" "lake"
        "sea" "ocean" "pond" "beach" "island" "cave" "jungle" "desert" "sunken" "rain" "rainy" "snow" "snowy" "ice"
        "wind" "windy" "storm" "fog" "foggy" "lightning" "thunder" "night" "day" "morning" "winter" "spring" "summer"
        "fall" "fire" "smoke" "earth" "planet" "mars" "space" "world" "wood" "log" "root" "seed" "bush" "vine" "reed"
        "loam"
        ;; Colors and sizes
        "color" "black" "white" "brown" "gray" "grey" "silver" "tan" "big" "little" "small" "tiny" "huge" "tall"
        "short" "long" "fat" "thin" "round" "square" "circle" "triangle"
        ;; Everyday words that are close to one above, or look like a slip in one
        "act" "agenda" "ago" "alive" "all" "always" "any" "anyway" "apply" "arose" "arrange" "art" "ask" "ate" "bad"
        "band" "bar" "bard" "base" "beat" "bellows" "bid" "bite" "bitten" "blend" "blew" "bluer" "blush" "boar"
        "boast" "bold" "bolt" "boom" "bored" "bottom" "bout" "bow" "bred" "brunch" "bunch" "burn" "burr" "but" "call"
        "came" "can" "cane" "cannot" "cart" "cast" "champ" "chat" "chimp" "chirpy" "chop" "chose" "chug" "clap"
        "close" "clove" "coal" "cold" "colt" "cone" "cost" "could" "crochet" "crocket" "cub" "cud" "curry" "cut"
        "dance" "dark" "dig" "dine" "dip" "dirty" "dish" "dive" "divider" "dock" "doggone" "done" "doodle" "doodles"
        "drag" "draw" "dream" "drench" "dry" "dug" "eat" "eighty" "end" "fairly" "fast" "fell" "fig" "find" "finish"
        "finished" "fishing" "fist" "fizz" "flea" "floater" "flopper" "florist" "flow" "fluffy" "follow" "follower"
        "footrest" "forecast" "foresee" "fort" "forty" "frisky" "froze" "fun" "funny" "furry" "fuzz" "fuzzy" "gave"
        "get" "gild" "give" "glad" "glib" "glow" "goblin" "god" "good" "got" "gown" "granddad" "greedy" "grow" "grown"
        "gruff" "had" "happy" "hard" "hart" "hate" "have" "hear" "hearty" "heat" "hello" "help" "herald" "here" "hide"
        "high" "him" "hip" "his" "hit" "hockey" "hoe" "hold" "hole" "homer" "hood" "hoot" "hop" "hopping" "hot" "how"
        "hum" "hundred" "hung" "hunt" "hurry" "hurt" "hush" "inside" "its" "jump" "just" "kick" "kilt" "kind" "kissy"
        "knit" "knitted" "know" "lab" "lamb" "lame" "late" "laugh" "lava" "learn" "leash" "left" "lender" "let" "lick"
        "lie" "like" "line" "linen" "list" "listen" "live" "load" "loaf" "loft" "look" "loom" "loose" "lose" "lost"
        "loud" "lover" "low" "lower" "lunar" "lunchbox" "macaroon" "made" "magnet" "magnetic" "make" "mall" "mane"
        "many" "maple" "march" "maroon" "mash" "mean" "mellow" "melt" "mess" "met" "mind" "mitt" "moan" "moody" "more"
        "moron" "most" "mow" "much" "muffler" "multiple" "musician" "nap" "nasty" "nave" "nay" "near" "new" "nice"
        "nod" "none" "noon" "not" "noted" "now" "oar" "oddish" "off" "old" "olden" "oozy" "open" "orang" "other" "our"
        "out" "outage" "over" "owe" "own" "pack" "pane" "pat" "pay" "peak" "pearl" "peek" "peel" "peep" "peppy" "pet"
        "pick" "pile" "pillar" "pinky" "pinned" "piper" "pit" "pity" "play" "please" "plush" "poach" "poet" "poke"
        "pole" "pooh" "pool" "poor" "pop" "poppy" "pose" "posey" "potion" "pouch" "pour" "prank" "prison" "prune"
        "publish" "pull" "pun" "punk" "pure" "purpose" "purrfect" "purse" "pus" "push" "put" "quick" "quiet" "raff"
        "rag" "rail" "ran" "ranch" "range" "rap" "rapture" "raw" "reactor" "read" "ready" "real" "rear" "reef" "rent"
        "rest" "rich" "ride" "right" "rink" "rip" "rise" "roam" "robe" "rocky" "rode" "roe" "roll" "rosy" "rouse"
        "rub" "rule" "run" "runny" "ruse" "rust" "sad" "safe" "said" "sang" "satin" "say" "scar" "scarce" "scared"
        "score" "see" "send" "sew" "shake" "sharp" "sheet" "shell" "shirtless" "shot" "should" "showboat" "shrimp"
        "shut" "shy" "sick" "sign" "silly" "sin" "singe" "sip" "sit" "skate" "skip" "sleep" "sleepy" "slime" "slimy"
        "sling" "slow" "smart" "smell" "smile" "smitten" "smooch" "snort" "soak" "soft" "some" "son" "soon" "sorrow"
        "sorry" "sour" "spin" "spine" "splash" "spun" "spunk" "spunky" "stage" "stand" "starchy" "stare" "stark"
        "start" "started" "stay" "steal" "steam" "stem" "step" "stew" "sting" "stir" "stop" "stork" "story" "straight"
        "strange" "strong" "stuck" "stuff" "suit" "sundries" "sung" "sunk" "sunlit" "sunspot" "super" "surprise"
        "sweep" "sweet" "swim" "tag" "tail" "tale" "talk" "tap" "tar" "tarry" "taste" "tea" "teach" "teahouse" "team"
        "tear" "tease" "tee" "teeny" "teeth" "tell" "than" "thank" "that" "the" "them" "then" "there" "they" "thing"
        "think" "this" "throw" "thug" "tickle" "tidy" "tie" "tight" "time" "tin" "tingle" "tinkle" "tip" "tired"
        "tone" "too" "tool" "top" "topcoat" "toss" "touch" "tower" "traitor" "trap" "tray" "treat" "trick" "trinket"
        "trip" "true" "truth" "try" "tubby" "tug" "tummies" "tuna" "tuned" "tuner" "turn" "twang" "tweeter" "tweezers"
        "twig" "twin" "twinge" "twist" "ugly" "uncle" "unripe" "unset" "up" "uprise" "use" "vase" "very" "vest"
        "violate" "violent" "violist" "voice" "wag" "wait" "wake" "walk" "wander" "want" "warm" "wash" "watt" "wave"
        "way" "wear" "wet" "what" "wheat" "whee" "when" "where" "whip" "who" "why" "wide" "wiggle" "wild" "win" "wink"
        "wise" "wish" "woo" "wool" "work" "wow" "wrangle" "wrap" "write" "written" "wrong" "yell" "yes" "yet" "you"
        "young" "your" "yucky" "yum" "yummy" "zoom"))

    ;; (one . many), for plurals that do not follow the rules.
    (define play-odd-plurals
      '(("fish" . "fish") ("music" . "music") ("woods" . "woods") ("sheep" . "sheep") ("deer" . "deer") ("moose" . "moose")
        ("mouse" . "mice") ("goose" . "geese") ("foot" . "feet") ("tooth" . "teeth") ("child" . "children")
        ("person" . "people") ("man" . "men") ("woman" . "women") ("snowman" . "snowmen") ("leaf" . "leaves")
        ("wolf" . "wolves") ("potato" . "potatoes") ("tomato" . "tomatoes")))

    ;; Everything known, as (word . picture), with #f for no picture.
    (define play-vocabulary
      (append (apply append
                     (map (lambda (group) (map (lambda (word) (cons word (car group))) (cdr group))) play-picture-words))
              (map (lambda (word) (cons word #f)) play-other-words)))))
