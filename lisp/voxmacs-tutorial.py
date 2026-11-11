# Voxmacs scope practice.  A private copy: change it freely.
# Read the hats again before each command; they move when code changes.


# >> Say "chuck funk" and the hat of "summary".
#    Expect: the whole unused function below disappears.
def unused(summary):
    return summary.strip()


# >> Say "chuck arg" and the hat of "debug".
#    Expect: "debug" and its comma go: greet(name, greeting="Hello").
def greet(name, debug, greeting="Hello"):
    # >> Say "take statement" and the hat of "message" on the next line.
    #    Expect: the whole assignment is selected.
    message = f"{greeting}, {name}!"
    # >> Move point to the end of the file.  Say "bring line" and the
    #    hat of "print".
    #    Expect: a copy of the print line appears at point.
    print(message)
    return message


# >> Say "chuck block" and the hat of "second".
#    Expect: all three assignments disappear in one go.
first = 1
second = 2
third = 3


# >> Say "take every arg" and the hat of "height".
#    Expect: three cursors, selecting width, height and depth.  Type
#    "size" and all three change.  C-g goes back to one cursor.
def volume(width, height, depth):
    return width * height * depth


# >> Say "change funk name" and the hat of "width" above.
#    Expect: "volume" goes and the cursor waits in its place.
# >> Say "take every branch" and the hat of "zero".
#    Expect: three cursors, on the if, the elif and the else branch.
def sign(n):
    if n > 0:
        return "positive"
    elif n < 0:
        return "negative"
    else:
        return "zero"
