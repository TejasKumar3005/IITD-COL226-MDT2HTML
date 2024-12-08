fun mdt2html (filename: string) =
    let

        val infile = TextIO.openIn (filename ^ ".mdt")
        val md_content = TextIO.inputAll infile

        fun tokenize (str: string, delim: char): string list =
            case String.fields (fn c => c = delim) str of
                [] => []  (* handle empty input string *)
            | tokens => tokens


        val lines = tokenize( md_content, #"\n")
        val outfile = TextIO.openOut (filename ^ ".html")

        fun writeLine (line: string): unit = 
            TextIO.output (outfile, line ^ "\n")
        
        fun takeWhile (p: 'a -> bool) (lst: 'a list) : 'a list =
            case lst of
                [] => []
                | x :: xs => if p x then x :: takeWhile p xs
                            else []

        fun takeWhilemod (p: 'a list -> bool) (lst: 'a list) : 'a list =
            case lst of
                [] => []
                | _ =>
                    let
                    val x = hd lst
                    val xs = tl lst
                    in
                    if p lst then x :: (takeWhilemod (p) xs ) else []
                    end

        fun dropWhile (f: 'a -> bool) (l: 'a list) =
            case l of
                [] => []
                | x :: xs => if f x then dropWhile (f) xs else l

        fun dropWhilemod (f: 'a list -> bool) (l: 'a list) =
            case l of
                [] => []
                | _ =>
                    let 
                    val xs = tl l
                    in
                    if f l then dropWhilemod (f) xs else l
                    end

        fun index ( s: string, c: char) : int  =
            let
                fun loop (i: int, s: string) : int =
                    if String.sub(s, i) = c then
                        i
                    else if i = size s - 1 then
                        0
                    else
                        loop (i + 1, s)
            in
                loop (0, s)
            end

        fun contains (s : string, sub : string) =
            let
                val len = String.size sub
                fun loop (i : int) =
                    if i + len > String.size s then false
                    else if String.substring (s, i, len) = sub then true
                    else loop (i + 1)
            in
                loop 0
            end

        fun findIndex (str: string, sub: string, i : int) =
            if String.size(sub) + i > String.size(str) then i
            else if String.substring (str, i, String.size sub) = sub then i
            else findIndex (str, sub, i +1)

        fun stringToList (s:string) =
            let
                val len = String.size s
                fun loop (i:int, acc:string list) =
                    if i = len then acc
                    else loop (i + 1, Char.toString((String.sub (s, i))) :: acc)
            in
                rev(loop (0, []))
            end

        fun remove_leading_space (s: string) =
            let
                val len = String.size s
                fun loop (i: int) =
                    if i = len then s
                    else if String.sub (s, i) = #" " then loop (i + 1)
                    else String.substring (s, i, len - i)
            in
                loop (0)
            end

        fun splitBySeparator (str: string, sep: string) =
            let
                val limit = String.size(str) + 1
                val index = findIndex (str, sep, 0)

                fun splitHelper acc str =
                    let 
                        val index_sep = findIndex (str, sep, 0)
                        val limit_str = String.size(str)
                    in
                    if index_sep >= limit_str then List.rev (str :: acc)
                    else
                        let
                            val prev = String.substring (str, 0, index_sep)
                            val after = String.substring (str, index_sep + 1, String.size(str) - index_sep -1)
                        in
                            splitHelper (prev :: acc) after
                        end
                    end
            in
                splitHelper [] str
            end

        fun isDigit (s: string) =
            if s = "0" orelse s = "1" orelse s = "2" orelse s = "3" orelse s = "4" orelse s = "5" orelse s = "6" orelse s = "7" orelse s = "8" orelse s = "9" then true
            else false;
        
        fun handleLines (lines: string list): unit =
            let 
                val line = hd lines

                fun handleinLine (line: string) =
                    let 
                        fun loop (i: int, acc: char list,line:string,inbold:bool,intalic:bool,inunder:bool,incode:bool) =
                            if i > String.size(line) -1 then 
                            (if inbold orelse intalic orelse inunder then raise (Fail "text features not closed properly at ") else implode acc)
                            (* if inhtml orelse substring (line, i,if (i + 2 > String.size(line)) then 0 else 2) = "<" then
                                if String.sub (line, i) = #">" then
                                    loop (i + 1, acc@[#"<"]@[#"/"]@[#"p"]@[#">"],line,inbold,intalic,inunder,incode,false)
                                else
                                    loop (i + 1, acc@[String.sub (line, i)],line,inbold,intalic,inunder,incode,inhtml) *)

                            else if String.sub (line, i) = #"\\" then
                                (
                                loop(i + 2, (acc @ [(String.sub (line, i+1))]) ,line,inbold,intalic, inunder,incode) )
                            
                            else if substring (line, i,if (i + 2 > String.size(line)) then 0 else 2) = "**" then
                                if inbold then
                                    loop (i + 2, (acc @ [#"<"])@[#"/"]@[#"s"]@[#"t"]@[#"r"]@[#"o"]@[#"n"]@[#"g"]@[#">"],line,not inbold,intalic,inunder,incode)
                                else
                                    loop (i + 2, acc@[#"<"]@[#"s"]@[#"t"]@[#"r"]@[#"o"]@[#"n"]@[#"g"]@[#">"],line, not inbold,intalic,inunder,incode)
                            
                            else if String.sub (line, i) = #"_" then
                                if inunder then
                                    loop(i + 1, (acc @ [#"<"])@[#"/"]@[#"u"]@[#">"],line,inbold,intalic,not inunder,incode)
                                else
                                    loop(i + 1, acc@[#"<"]@[#"u"]@[#">"],line,inbold,intalic,not inunder,incode)
                            
                            else if String.sub (line, i) = #"*" then
                                if intalic then
                                    loop(i + 1, (acc @ [#"<"])@[#"/"]@[#"i"]@[#">"],line,inbold,not intalic,inunder,incode)
                                else
                                    loop(i + 1, acc@[#"<"]@[#"i"]@[#">"],line,inbold,not intalic,inunder,incode)
                            else if String.sub (line, i) = #"`" then
                                if incode then
                                    loop(i + 1, (acc @ [#"<"])@[#"/"]@[#"c"]@[#"o"]@[#"d"]@[#"e"]@[#">"],line,inbold,intalic,inunder,not incode)
                                else
                                    loop(i + 1, acc@[#"<"]@[#"c"]@[#"o"]@[#"d"]@[#"e"]@[#">"],line,inbold,intalic,inunder,not incode)
                            else if String.sub(line,i) = #"[" andalso contains((substring (line,i,String.size(line) -i)) ,"](http") then
                                let
                                    val rem_line = substring (line,i,String.size(line) -i)
                                    val link_text = substring (rem_line, 1, index (rem_line, #"]") - 1)
                                    val _ = if link_text = "" then raise (Fail "link text cannot be empty") else ()
                                    val _ = if not (contains(rem_line,")")) then raise (Fail "incorrect format of link referencing") else ()
                                    val link_url = substring (rem_line, index (rem_line, #"(") + 1, index (rem_line, #")") - index (rem_line, #"(") - 1)
                                in
                                    loop(i + index(rem_line, #")")+1,acc@(explode("<a href='" ^ link_url ^ "'>" ^ (loop (0, [],link_text,inbold,intalic,inunder,incode)) ^ "</a>")),line,inbold,intalic,inunder, incode)
                                end
                            else if substring (line, i, if (i + 4 > String.size(line)) then 0 else 4) = "http" then
                                let
                                    val rem_line = substring (line,i,String.size(line) -i)
                                    val http_i = i
                                    val len_link = findIndex(rem_line, " ",0)
                                    val link_url = substring (rem_line, 0, len_link )
                                in
                                    loop(i + len_link +1,acc@(explode("<a href='" ^ link_url ^ "'>" ^ link_url ^ "</a> ")),line,inbold,intalic,inunder, incode)
                                    
                                end
                            else 

                                loop(i + 1, acc @ [String.sub (line, i)],line,inbold,intalic,inunder,incode)

                            
                    in
                        writeLine (loop (0, [],line,false,false,false,false))
                    end
                    

                fun handleLine (lines: string list, line: string (*, inlist: bool, new_para: bool, close_para: bool*) ) =            
                    case stringToList(line) of
                        
                        " " :: rest => 
                            let
                                val space = length (takeWhile (fn c => c = " ") rest) + 1
                                val without_space = substring(line, space, size line - space)
                            in
                                if space > 3 then
                                    writeLine("<pre><code>"^ without_space ^ "</code></pre>")
                                else
                                handleinLine (without_space)
                            end
                        | "#" :: rest =>
                            let
                                val heading_level = length (takeWhile (fn c => c = "#") rest) + 1
                                val heading_text = concat (dropWhile (fn c => (c = "#") orelse (c = " ")) rest)
                            in
                                if heading_level < 7 then writeLine (concat ["<h", Int.toString heading_level, ">", heading_text, "</h", Int.toString heading_level, ">"]) else raise (Fail "Incorrect Headling Level")

                                
                            end
                    
                        | _ =>
                            let 
                                val next = if lines = [] then [] else (tl (lines))
                                val next_line = if next = [] then "" else (hd (next))
                                val next_line_list = stringToList(next_line)
                            in
                               (
                                handleinLine line ;
                                if (dropWhile (fn c => c = " ") (next_line_list)) = [] then writeLine("</p>") else ()
                                )
                            end


            in
                case stringToList(line) of 
                    [] => 
                    let 
                        val next = if lines = [] then [] else (tl (lines))
                    in
                        if next <> [] then handleLines next else ()
                    end

                    |">" :: rest => 
                        let 
                            val lines_in_block = takeWhile (fn l => substring(l,0, if String.size(l)>0 then 1 else 0) = ">") lines
                            val rest_lines = dropWhile (fn l => substring(l,0, if String.size(l)>0 then 1 else 0) = ">") lines
                            val lines_to_implement = List.map (fn this_line => concat (dropWhile (fn c => c = " " ) (stringToList( substring(this_line,1, String.size(this_line)-1))))) lines_in_block
                        in  
                            
                            writeLine("<blockquote>\n");
                            if lines_to_implement <> [] then handleLines (lines_to_implement) else ();
                            writeLine("</blockquote>\n");
                            if rest_lines <> [] then handleLines (rest_lines) else ()
                        end
                    | "<" :: "<"::rest =>
                        let
                            val rows = takeWhile (fn l => substring(l,0,2) <> ">>") (tl(lines))
                            val rest_lines = dropWhile (fn l => substring(l,0,2) <> ">>") (tl(lines))
                        in
                            writeLine("<CENTER><table border='1'>\n");
                            app (fn l => (writeLine("<tr>"); app (fn entry => (writeLine("<td>"); handleinLine (entry) ; writeLine("</td>\n"))) (splitBySeparator(l, "|"));writeLine("</tr>")) ) rows;
                            writeLine("</table></center>\n");
                            if tl (rest_lines) <> [] then handleLines (tl(rest_lines)) else ()
                        end
                    | "-"::rest =>
                        let 
                            val dash_level = length (takeWhile (fn c => c = "-" orelse c = " ") rest)
                            val other = dropWhile (fn c => c = "-" orelse c = " ") rest
                            val noword = if other = [] then true else false
                        in  
                            if dash_level > 1 andalso noword then
                                    (writeLine ("<hr />");
                                    handleLines (tl lines))
                            else
                                let
                                    val lines_in_list = takeWhilemod (fn ls => 
                                                                            let 
                                                                                val l = hd ls
                                                                                (* val l2 = hd (tl (ls)) *)
                                                                            in
                                                                                substring(l,0, if String.size(l)>0 then 1 else 0) = "-" orelse substring (l, 0, if (2 > String.size(l)) then 0 else 2) = "  " orelse l = "" orelse l = " "  
                                                                            end) lines
                                    val rest_lines = dropWhilemod (fn ls => 
                                                                            let 
                                                                                val l = hd ls
                                                                                (* val l2 = hd (tl (ls)) *)
                                                                            in
                                                                                substring(l,0, if String.size(l)>0 then 1 else 0) = "-" orelse substring (l, 0, if (2 > String.size(l)) then 0 else 2) = "  " orelse l = "" orelse l = " "
                                                                            end) lines

                                    

                                    fun parser (list: string list, out: string list list) =
                                        if list = [] then out else(
                                        let
                                        val pointer_line = [substring((hd list),1,String.size((hd list))-1)]
                                        val rest_lines = tl list 
                                        val in_bullet = List.map (fn l => substring((l),if String.size(l) > 2 then 2 else 0, if String.size(l) > 2 then (String.size((l))-2) else 0)) ( takeWhile (fn l => not (substring(l,0, if String.size(l)>0 then 1 else 0) = "-") ) rest_lines)
                                        in 
                                        parser(dropWhile (fn l => not (substring(l,0, if String.size(l)>0 then 1 else 0) = "-") ) rest_lines , out@[pointer_line@(in_bullet)])
                                        end)
                                         
                                    val lines_to_implement = parser(lines_in_list,[])

                                in (writeLine("<ul>\n");
                                    if lines_to_implement <> [] then (app (fn l => (writeLine("<li>");handleLines(l);writeLine("</li>"))) lines_to_implement) else ();
                                    writeLine("</ul>\n");
                                    if rest_lines <> [] then handleLines (rest_lines) else ())
                                end
                        end
                    | _ => 
                        let 
                            val next = tl lines 
                            val line_list = stringToList(line)
                            val is_ordered_list =  if (if (dropWhile (fn c => isDigit (c) ) line_list ) = [] then "" else hd (dropWhile (fn c => isDigit (c) ) line_list )) = "." then true else false
                        in
                            if is_ordered_list then
                                let
                                    val lines_in_list = takeWhilemod (fn ls => 
                                                                            let 
                                                                                val l = if ls = [] then "" else hd ls 
                                                                                val line_list = stringToList(l)
                                                                                (* val l2 = hd (tl (ls)) *)
                                                                            in
                                                                                 ( ((if (dropWhile (fn c => isDigit (c) ) line_list ) = [] then "" else( hd (dropWhile (fn c => isDigit (c) ) line_list ))) = "." ) andalso isDigit(substring( l,0,if (1 > String.size(l)) then 0 else 1))) orelse substring (l, 0, if (2 > String.size(l)) then 0 else 2) = "  " orelse l = ""  orelse l = " "
                                                                            end) lines
                                    val rest_lines = dropWhilemod (fn ls => 
                                                                            let 
                                                                                val l = if ls = [] then "" else hd ls
                                                                                val line_list = stringToList(l)

                                                                                (* val l2 = hd (tl (ls)) *)
                                                                            in
                                                                                ( ((if (dropWhile (fn c => isDigit (c) ) line_list ) = [] then "" else( hd (dropWhile (fn c => isDigit (c) ) line_list ))) = "." ) andalso isDigit(substring( l,0,if (1 > String.size(l)) then 0 else 1))) orelse substring (l, 0, if (2 > String.size(l)) then 0 else 2) = "  " orelse l = "" orelse l = " "
                                                                            end) lines


                                    fun parser (list: string list, out: string list list) =
                                        if list = [] then out else(
                                        let
                                        val pointer_line = [substring((hd list),findIndex((hd list),".",0)+1, String.size((hd list))-findIndex((hd list),".",0)-1)]
                                        val rest_lines = tl list 
                                        val in_bullet = List.map (fn l => substring((l),if String.size(l) > 2 then 2 else 0, if String.size(l) > 2 then (String.size((l))-2) else 0) ) ( takeWhile (fn l => not (isDigit(substring( l,0,if (1 > String.size(l)) then 0 else 1))) ) rest_lines)
                                        in 
                                        parser(( dropWhile (fn l => not (isDigit(substring( l,0,if 1 > String.size(l) then 0 else 1))))  rest_lines) , out@[pointer_line@(in_bullet)] )
                                        end)
                                                                        
                                    val lines_to_implement = parser( lines_in_list, [])
                                
                                in (writeLine("<ol>\n");
                                    
                                    if lines_to_implement <> [] then (app (fn l => (writeLine("<li>");handleLines(l);writeLine("</li>"))) lines_to_implement) else ();
                                    writeLine("</ol>\n");
                                    if rest_lines <> [] then handleLines (rest_lines) else ())
                                end
                            else
                               (handleLine (lines,line); 
                                if next <> [] then handleLines next else ())
                        end
            end
    in
        writeLine "<html><head></head><body>";
        handleLines lines;
        writeLine "</body></html>";
        TextIO.closeOut outfile;
        TextIO.closeIn infile
    end;


(* Example usage: *)
mdt2html "C:/IITD/python learning projects/COL 226/mdtab-2023"


