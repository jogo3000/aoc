(ns day2
  (:require [clojure.string :as str]))

(def puzzle-input "oyoyryrrboorybovvyyrvvovryorvrbovoryovyvrryyyovrrovvryrorborobovoooyvybvrrbvvrrrobvvoooyorvbroyrryoboyvorvoyoyvrrvyroorvrrrovorvrrvrrrrrvbovbrvbyoryorrrorvbyoyvroororrroooobyrbrrobrvrrrrvooorobvrrovrovooryvyoobvvvrvvvyyroovrovrvbvrovbbyrrrorrbbvorbovyoovvbyoyyovrrrrbrvyrvyrvorrvryrorrrrvbrrvoryvrovyooyrvryrorbovrrvbryryoroboyooroooyyryorrvvryvooyovoboyovyryryyybyovrrvovooryyrryoboybvorrvrbbyvoyorovooyrobyrrryyooovvorvbobbryrrvvvorbrbvoorbrooroovboryvoryyyryobybbrrovoyvoryryrryrooooooyyrvvrvrrooovrvvryvyvrvoyorvyrbbbroyoyoooyroyyyoooryrryvryryvybrrrrbovvborvyyyvrvbvyyybyryryoyvvorvooooboorrooorrryvobbboyorrybrorvoyrrvryvoyrorboyryovoyoooorryrovrvvrrvrboobrvrvrvroobybyrryorvybvoyovrybyrroovrovrrovbyoroorvyvooooyrrooyovrrvborooroyyovbrroyvrbvyyvyoryyoovovoybrobryorovroyoorbvbyvyyrryorboyovoovybororrryvovvoryovoororvvryrrobrovyvovryvyovoryrryrvvvvybyrbyvvvybrrrrborororrrvvyvvorrybvvbyoyrrovrvvorvbrorrovrvrvoorovyvbyrbyboybbovorvborroovbryorvrrorrbvovororyrvyroovooyrbyvyrvvyrvryrvoyvoyyyrovvybyyrobrrrvrvyoorrbvrvyobbyvvyoyoyvryorrrororryvoryyoyvvvbvybrrybo")

(def sample1 "obbvb")

(def pattern "roygbv")

(def positions
  (into {}
        (map-indexed (fn [i v] [v i]) pattern)))

(defn find-color [c pos]
      (let [target (get positions c)]
        (cond (= target pos) 6
              (> target pos) (- target pos)
              (< target pos) (+ 6 (- target pos)))))

(defn run-program [program]
  (let [length (count pattern)]
    (loop [program (vec program)
           position 0
           steps 0]
      (if (empty? program) steps
          (let [d (find-color (first program) position)]
            (recur
             (rest program)
             (mod (+ position d) 6)
             (+ steps d)))))))

(run-program sample1)
(run-program "roygbv")
(run-program "vbgyor")
(run-program "vvvvvv")

(run-program puzzle-input) ; 3937
