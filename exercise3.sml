functor F(M: ORD_MAP where type Key.ord_key = string)
         (S: ORD_SET where type Key.ord_key = string) :>
sig
  val proc: string list -> S.set M.map
end =
struct
  fun proc filenames = 
    let
      fun strsplit s = String.tokens Char.isSpace s
      
      fun readFile filePath =
        let 
          val fd = TextIO.openIn filePath
          val s = TextIO.inputAll fd
          val _ = TextIO.closeIn fd
        in 
          strsplit s 
        end
      
      fun addWord (word, filename, wordMap) =
        case M.find (wordMap, word) of
          NONE => M.insert (wordMap, word, S.singleton filename)
        | SOME fileSet => M.insert (wordMap, word, S.add (fileSet, filename))
      
      fun processFile (filename, wordMap) = 
        let
          val words = readFile filename
        in 
          foldl (fn (word, acc) => addWord (word, filename, acc)) wordMap words
        end
    in 
      foldl processFile M.empty filenames
    end
end

structure StringKey : ORD_KEY =
struct
  type ord_key = string
  val compare = String.compare
end

structure StringMap = RedBlackMapFn(StringKey)
structure StringSet = RedBlackSetFn(StringKey)

structure WordIndex = F(StringMap)(StringSet)

val result = WordIndex.proc ["a.txt", "b.txt"];
