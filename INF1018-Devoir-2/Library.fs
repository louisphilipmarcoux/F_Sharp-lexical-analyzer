namespace INF1018_Devoir_2

open System
open System.Collections.Generic

(* 
Construisez un automate d'analyse lexicale pour cet alphabet
d'un langage d'arithmétique simple :

<var> := A | B | C
<int> := Séquence de chiffre représentant un entier valide
<op> := + | - | * | /

Basez votre automate sur l'approche procédurale 
basée sur les diagrammes d'états-transitions.
*)

module Lex =
    type Var = A | B | C
    type Op = Plus | Minus | Multiply | Divide
    type LexicalUnit = Var of Var | Int of int | Op of Op
    
    type IndexedString = { string: string; mutable index : int; output: List<LexicalUnit> }

    let peekChar { string = string; index = index } = 
        if index < string.Length
        then Some string.[index]
        else None

    let incIndex istring =
        istring.index <- istring.index + 1
        
    let popChar istring =
        let c = peekChar istring
        incIndex istring
        c

    let skipWhitespace istring =
        while peekChar istring = Some ' ' do incIndex istring

    // Prend une chaîne de caractère en entrée et retourne la structure
    // lexicale Assign si la chaîne en entrée est une expression du langage 
    // d'assignation valide.
    let parse string =
        // Initialise un enregistrement pour suivre la position actuelle de l'analyse dans la chaîne.
        let istring = { string = string; index = 0; output = new List<LexicalUnit>() } 
        // Utilise une liste mutable (ResizeArray).
        let tokens = ResizeArray<LexicalUnit>()

        // Boucle tant qu'il reste des caractères à traiter.
        while istring.index < istring.string.Length do
            // Saute les espaces.
            skipWhitespace istring

            // Vérifie le caractère à la position actuelle sans le consommer.
            match peekChar istring with
            | None -> () // Si à la fin de la chaîne, ne rien faire et laisser la boucle se terminer.
            | Some c ->
                // Si le caractère est un chiffre, l'analyse comme faisant partie d'un entier.
                if Char.IsDigit c then
                    let startIndex = istring.index
                    // Continue d'avancer tant que les caractères suivants sont aussi des chiffres.
                    while (peekChar istring |> Option.exists Char.IsDigit) do
                        incIndex istring
                
                    // Extrait la sous-chaîne qui forme le nombre complet.
                    let numStr = istring.string.Substring(startIndex, istring.index - startIndex)
                    // Convertit la chaîne numérique en un entier.
                    let num = Int32.Parse(numStr)
                    // Ajoute le jeton entier à notre liste.
                    tokens.Add(Int num)
                // Si ce n'est pas un chiffre, le traite comme un jeton d'un seul caractère (variable ou opérateur).
                else
                    // Consomme le caractère pour avancer la position.
                    let singleChar = popChar istring |> Option.get
                    // Fait correspondre le caractère à son unité lexicale et l'ajoute à la liste.
                    match singleChar with
                    | 'A' -> tokens.Add(Var A)
                    | 'B' -> tokens.Add(Var B)
                    | 'C' -> tokens.Add(Var C)
                    | '+' -> tokens.Add(Op Plus)
                    | '-' -> tokens.Add(Op Minus)
                    | '*' -> tokens.Add(Op Multiply)
                    | '/' -> tokens.Add(Op Divide)
                    // Si le caractère ne fait pas partie du langage, lève une erreur.
                    | other -> failwithf "Unrecognized character: '%c'" other

        // Convertit la liste mutable de jetons en une liste F# immuable pour la valeur de retour.
        tokens |> List.ofSeq