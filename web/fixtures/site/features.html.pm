#lang pollen
◊(define local "a local value")
◊(define (shout . xs) `(strong ,@xs "!"))

One: ◊undefined-tag{plain}
Two: ◊note{a} ◊note{b}
Three: ◊shout{◊local}
Four: ◊twice[◊em{dup}]
Five: ◊(apply em (for/list ([i 3]) (shout (number->string i))))
Six: ◊when/splice[#f]{◊em{never}}
Seven: ◊em{two
lines 😀} ◊em{after emoji}
◊; a comment with ◊em{nothing} to see
Eight: ◊|local| ◊"quoted" ◊em|{literal ◊em{no} |◊em{yes}}|
