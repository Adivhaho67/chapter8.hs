---------------------------------------------------------
-- HC8T1: Type Synonyms and Basic Function
---------------------------------------------------------
type Address = String
type Value = Int

generateTx :: Address -> Address -> Value -> String
generateTx from to val =
    "From: " ++ from ++ ", To: " ++ to ++ ", Value: " ++ show val

---------------------------------------------------------
-- HC8T2: New Types and Data Constructors
---------------------------------------------------------
data PaymentMethod = Cash | Card | Cryptocurrency
    deriving (Show)

data PersonType = PersonType {
    personName :: String,
    personAddress :: (String, Int),
    paymentMethod :: PaymentMethod
} deriving (Show)

bob :: PersonType
bob = PersonType "Bob" ("123 Main St", 101) Cash

---------------------------------------------------------
-- HC8T3: Algebraic Data Types and Functions
---------------------------------------------------------
data ShapeADT = Circle Float | Rectangle Float Float

area :: ShapeADT -> Float
area (Circle r) = pi * r * r
area (Rectangle w h) = w * h

circleArea5 :: Float
circleArea5 = area (Circle 5)

rectangleArea10x5 :: Float
rectangleArea10x5 = area (Rectangle 10 5)

---------------------------------------------------------
-- HC8T4: Record Syntax for Employee
---------------------------------------------------------
data Employee = Employee {
    empName :: String,
    experienceInYears :: Float
} deriving (Show)

richard :: Employee
richard = Employee "Richard" 7.5

---------------------------------------------------------
-- HC8T5: Record Syntax for Person
---------------------------------------------------------
data PersonRec = PersonRec {
    name :: String,
    age :: Int,
    isEmployed :: Bool
} deriving (Show)

person1 :: PersonRec
person1 = PersonRec "Alice" 30 True

person2 :: PersonRec
person2 = PersonRec "Tom" 25 False

---------------------------------------------------------
-- HC8T6: Record Syntax for Shape Variants
---------------------------------------------------------
data ShapeRec = CircleRec {
                    center :: (Float, Float),
                    color :: String,
                    radius :: Float
                }
              | RectangleRec {
                    width :: Float,
                    height :: Float,
                    color :: String
                } deriving (Show)

circleInstance :: ShapeRec
circleInstance = CircleRec (0,0) "Red" 5

rectangleInstance :: ShapeRec
rectangleInstance = RectangleRec 10 5 "Blue"

---------------------------------------------------------
-- HC8T7: Data Types and Describing Animals
---------------------------------------------------------
data Animal = Dog String | Cat String

describeAnimal :: Animal -> String
describeAnimal (Dog name) = "This is a dog named " ++ name
describeAnimal (Cat name) = "This is a cat named " ++ name

myDog :: Animal
myDog = Dog "Rex"

myCat :: Animal
myCat = Cat "Whiskers"

---------------------------------------------------------
-- HC8T8: Type Synonyms and Greeting Function
---------------------------------------------------------
type Name = String
type Age = Int

greet :: Name -> Age -> String
greet n a = "Hello " ++ n ++ "! You are " ++ show a ++ " years old."

---------------------------------------------------------
-- HC8T9: Record Type and Transaction Function
---------------------------------------------------------
data Transaction = Transaction {
    from :: Address,
    to :: Address,
    amount :: Value,
    transactionId :: String
} deriving (Show)

createTransaction :: Address -> Address -> Value -> String
createTransaction f t v =
    let txId = "TX" ++ show (length f + length t + v)
    in txId

---------------------------------------------------------
-- HC8T10: Deriving Show for Book
---------------------------------------------------------
data Book = Book {
    title :: String,
    author :: String,
    year :: Int
} deriving (Show)

myBook :: Book
myBook = Book "Haskell Programming" "John Doe" 2025

---------------------------------------------------------
-- MAIN FUNCTION (tests all tasks)
---------------------------------------------------------
main :: IO ()
main = do
    putStrLn "HC8T1: generateTx"
    putStrLn (generateTx "Alice" "Bob" 100)

    putStrLn "\nHC8T2: PersonType bob"
    print bob

    putStrLn "\nHC8T3: area of Circle and Rectangle"
    print circleArea5
    print rectangleArea10x5

    putStrLn "\nHC8T4: Employee richard"
    print richard

    putStrLn "\nHC8T5: Persons with employment status"
    print person1
    print person2

    putStrLn "\nHC8T6: Shape Instances"
    print circleInstance
    print rectangleInstance

    putStrLn "\nHC8T7: Animals"
    putStrLn (describeAnimal myDog)
    putStrLn (describeAnimal myCat)

    putStrLn "\nHC8T8: Greet Function"
    putStrLn (greet "Alice" 30)

    putStrLn "\nHC8T9: Transaction"
    print (createTransaction "Alice" "Bob" 250)

    putStrLn "\nHC8T10: Book"
    print myBook
