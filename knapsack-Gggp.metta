!(bind! items (
  (2 3)  
  (3 4) 
  (4 5)  
  (5 6)  
  (7 2)  
))

!(bind! capacity 10)

!(bind! item-len 5)

!(bind! genome-len 10)

!(bind! population-size 4)

!(bind! generations 2)

!(bind! mutation-rate 0.1)

!(bind! crossover-rate 0.6)

!(bind! top 3)

!(bind! max-codon 255)

!(bind! seed 42)

(= (next-rand)
  (let* (
      ($new (mod (+ (* seed 1103515245) 12345) 2147483648))
    )
    (bind! seed $new)
    $new
  )
)



(= (random-int $min $max)
  (if (<= $max $min)
    $min
    (let* (
        ($range (- $max $min))
        ($rand (next-rand))
        ($val (mod $rand $range))
      )
      (+ $min $val)
    )
  )
)


!(let* (
    ($min 0)
    ($max 10)
    ($r (random-int $min $max))
    )
    (if (and (>= $r $min) (<= $r $max))
      (println! ("Test random-int passed: " $r))
      (println! ("Test random-int failed: " $r))
    )
)


(= (random-float $min $max)
  (if (<= $max $min)
    $min
    (let* (
        ($range (- $max $min))
        ($rand (next-rand))
        ($f (/ $rand 2147483647.0))
      )
      (+ $min (* $f $range))
    )
  )
)
!(let* (
    ($min 0.0)
    ($max 1.0)
    ($r (random-float $min $max))
    )
    (if (and (>= $r $min) (<= $r $max))
      (println! ("Test random-float passed: " $r))
      (println! ("Test random-float failed: " $r))
    )
)
(= (mod $a $b)
  (if (or (< $a 0) (<= $b 0))
    0 
    (if (< $a $b)
      $a
      (mod (- $a $b) $b) 
    )
  )
)

(= (append-list $l1 $l2)
  (if (== $l1 ())
    $l2 
    (cons-atom (car-atom $l1) (append-list (cdr-atom $l1) $l2))
  )
)

(= (random-gene)
  (random-int 0 (+ max-codon 1)) 
)

(= (create-individual $n)
  (if (<= $n 0)
    () ; Base case: empty list if n <= 0.
    (let* (
        ($gene (random-gene))                
        ($rest (create-individual (- $n 1))) 
      )
      (cons-atom $gene $rest) 
    )
  )
)

!(let* (
    ($ind (create-individual genome-len))
    ($sz (size-atom $ind)))
    (if (== $sz genome-len)
      (println! ("Test create-individual passed: size" $sz))
      (println! ("Test create-individual failed: size" $sz))
    )
)

!(let* (
    ($ind (create-individual 1))
    ($gene (car-atom $ind)))
    (if (and (>= $gene 0) (<= $gene max-codon))
      (println! ("Test create-individual range passed"))
      (println! ("Test create-individual range failed"))
    )
)

(= (create-population $size)
  (if (<= $size 0)
    () 
    (let* (
        ($ind (create-individual genome-len))   
        ($rest (create-population (- $size 1))) 
      )
      (cons-atom $ind $rest) 
    )
  )
)

!(let* (
    ($pop (create-population 2))
    ($sz (size-atom $pop)))
    (if (== $sz 2)
      (println! ("Test create-population passed: size" $sz))
      (println! ("Test create-population failed: size" $sz))
    )
)

!(let* (
    ($pop (create-population 1))
    ($ind (car-atom $pop))
    ($sz (size-atom $ind)))
    (if (== $sz genome-len)
      (println! ("Test create-population ind size passed"))
      (println! ("Test create-population ind size failed"))
    )
)

(= (generate-bits $genome $n $original)
  (if (== $n 0)
    () 
    (let* (
        ($gen (if (== $genome ()) $original $genome))      
        ($codon (car-atom $gen))                            
        ($bit (mod $codon 2))                               
        ($rest-gen (cdr-atom $gen))                         
        ($rest-bits (generate-bits $rest-gen (- $n 1) $original)) 
      )
      (cons-atom $bit $rest-bits) 
    )
  )
)

(= (map-to-phenotype $genome)
  (generate-bits $genome item-len $genome) 
)

(= (sum-list $l)
  (if (== $l ())
    0 
    (+ (car-atom $l) (sum-list (cdr-atom $l))) 
  )
)

!(let* (
    ($genome (2 4 6 8 10 12 14 16 18 20))
    ($pheno (map-to-phenotype $genome))
    ($sz (size-atom $pheno)))
    (if (== $sz item-len)
      (println! ("Test map-to-phenotype length passed"))
      (println! ("Test map-to-phenotype length failed"))
    )
)

!(let* (
    ($genome (1 3))
    ($pheno (map-to-phenotype $genome))
    ($sz (size-atom $pheno))
    ($sum (sum-list $pheno)))
    (if (and (== $sz 5) (== $sum 5))
      (println! ("Test map-to-phenotype wrapping passed"))
      (println! ("Test map-to-phenotype wrapping failed"))
    )
)

(= (fitness $index $pheno $w $c)
  (if (>= $index item-len)
    $c 
    (let* (
        ($item (index-atom items $index))       
        ($value (index-atom $item 0))           
        ($weight (index-atom $item 1))          
        ($bit (index-atom $pheno $index))       
        ($new-w (if (== $bit 0) $w (+ $w $weight))) 
        ($new-c (if (== $bit 0) $c (+ $c $value)))   
      )
      (if (<= $new-w capacity)
        (fitness (+ $index 1) $pheno $new-w $new-c) 
        (fitness (+ $index 1) $pheno $w $c)         
      )
    )
  )
)

(= (eva-helper $genome)
  (let* (
      ($pheno (map-to-phenotype $genome)) 
      ($fit (fitness 0 $pheno 0 0))     
    )
    ($fit $genome) 
  )
)

!(let* (
    ($genome (1 1 1 1 1 1 1 1 1 1))
    ($tuple (eva-helper $genome))
    ($fit (car-atom $tuple)))
    (if (== $fit 12)
      (println! ("Test eva-helper all-1 passed:" $tuple))
      (println! ("Test eva-helper all-1 failed:" $tuple))
    )
)

!(let* (
    ($genome (0 0 0 0 0 0 0 0 0 0))
    ($tuple (eva-helper $genome))
    ($fit (car-atom $tuple)))
    (if (== $fit 0)
      (println! ("Test eva-helper all-0 passed:" $tuple))
      (println! ("Test eva-helper all-0 failed:" $tuple))
    )
)

(= (evaluate $population)
  (let* (
      ($scored (collapse (eva-helper (superpose $population)))) 
      ($dummy1 (println! ("Scored:" $scored)))                  
      ($sorted (selectionSort $scored))                         
      ($dummy2 (println! ("Sorted:" $sorted)))                   
      ($topN (top-n $sorted top))                               
      ($dummy3 (println! ("TopN:" $topN)))                       
    )
    $topN 
  )
)

!(let* (
    ($pop (create-population population-size))
    ($topN (evaluate $pop))
    ($sz (size-atom $topN)))
    (if (== $sz top)
      (println! ("Test evaluate size passed"))
      (println! ("Test evaluate size failed"))
    )
)

(= (top-n $pop $n)
  (if (or (== $n 0) (== $pop ()))
    () 
    (let* (
        ($head (car-atom $pop))         
        ($tail (cdr-atom $pop))         
        ($rest (top-n $tail (- $n 1)))  
      )
      (cons-atom $head $rest) 
    )
  )
)

!(let* (
    ($list ((10 (10)) (9 (9)) (8 (8))))
    ($res (top-n $list 2)))
    (if (== (size-atom $res) 2)
      (println! ("Test top-n passed"))
      (println! ("Test top-n failed"))
    )
)

(= (selectionSort $list)
  (if (== $list ())
    () 
    (let* (
        ($cur (find-max (car-atom $list) (cdr-atom $list))) 
        ($newList (remove-first $cur $list))                
        ($rest (selectionSort $newList))                   
      )
      (cons-atom $cur $rest) 
    )
  )
)

(= (remove-first $elem $list)
  (if (== $list ())
    () 
    (let* (
        ($head (car-atom $list)) 
        ($tail (cdr-atom $list)) 
      )
      (if (== $head $elem)
        $tail 
        (cons-atom $head (remove-first $elem $tail)) 
      )
    )
  )
)

(= (find-max $max $list)
  (if (== $list ())
    $max
    (let* (
        ($head (car-atom $list))                      
        ($head1 (car-atom $head))                     
        ($max1 (car-atom $max))                       
        ($new-max (if (> $head1 $max1) $head $max))   
        ($tail (cdr-atom $list))                      
      )
      (find-max $new-max $tail) 
    )
  )
)

!(let* (
    ($list ((5 (100)) (10 (200)) (3 (300))))
    ($sorted (selectionSort $list))
    ($best (car-atom $sorted))
    ($fit (car-atom $best)))
    (if (== $fit 10)
      (println! ("Test selectionSort passed"))
      (println! ("Test selectionSort failed"))
    )
)

(= (splitAt $n $list)
  (if (== $n 0)
    (() $list)
    (if (== $list ())
      (() ())
      (let* (
          ($x (car-atom $list))
          ($xs (cdr-atom $list))
          ($split (splitAt (- $n 1) $xs))
          ($left (car-atom $split))
          ($right (cdr-atom $split))
        )
        ((cons-atom $x $left) $right)
      )
    )
  )
)

!(let* (
    ($list (1 2 3 4))
    ($split (splitAt 2 $list))
    ($left (car-atom $split))
    ($right (cdr-atom $split)))
    (println! ("SplitAt test with (1 2 3 4) at 2 -> Left:" $left "Right:" $right))
)

(= (crossover $p1 $p2)
  (if (or (== $p1 ()) (== $p2 ()))
    $p1 
    (let* (
        ($len (size-atom $p1))                                  
        ($point (if (< $len 2) 1 (random-int 1 (- $len 1))))    
        ($split1 (splitAt $point $p1))                          
        ($head1 (car-atom $split1))                             
        ($split2 (splitAt $point $p2))                          
        ($tail2 (cdr-atom $split2))                             
      )
      (append-list $head1 $tail2) 
    )
  )
)

!(let* (
    ($p1 (1 2 3))
    ($p2 (4 5 6))
    ($child (crossover $p1 $p2))
    ($sz (size-atom $child)))
    (if (== $sz 3)
      (println! ("Test crossover passed"))
      (println! ("Test crossover failed"))
    )
)

(= (mutate $ind $rate)
  (if (== $ind ())
    () 
    (let* (
        ($gene (car-atom $ind))                              
        ($tail (cdr-atom $ind))                              
        ($mut (if (< (random-float 0.0 1.0) $rate) (random-gene) $gene)) 
        ($mut-tail (mutate $tail $rate))                    
      )
      (cons-atom $mut $mut-tail) 
    )
  )
)

!(let* (
    ($ind (1 2 3))
    ($mut (mutate $ind 0.0))
    ($sz (size-atom $mut)))
    (if (and (== $sz 3) (== (car-atom $mut) 1))
      (println! ("Test mutate no-change passed"))
      (println! ("Test mutate no-change failed"))
    )
)

(= (generate-pop $size $topN)
  (if (or (== $size 0) (== $topN ()))
    () ; Base case.
    (let* (
        ($sz (size-atom $topN))                           
        ($parent-range (max 0 (- $sz 1)))                
        ($idx1 (random-int 0 $parent-range))              
        ($parent1 (index-atom $topN $idx1))              
        ($idx2 (random-int 0 $parent-range))              
        ($parent2 (index-atom $topN $idx2))               
        ($p1 (cdr-atom $parent1))                        
        ($p2 (cdr-atom $parent2))                         
        ($r (random-float 0.0 1.0))                       
        ($cross (if (< $r crossover-rate) (crossover $p1 $p2) $p1)) 
        ($child (mutate $cross mutation-rate))            
        ($valid-child (if (== $child ()) $p1 $child))     
        ($rest (generate-pop (- $size 1) $topN))          
      )
      (cons-atom $valid-child $rest) 
    )
  )
)

!(let* (
    ($topN ((10 (1 2 3)) (9 (4 5 6))))
    ($newpop (generate-pop 2 $topN))
    ($sz (size-atom $newpop)))
    (if (== $sz 2)
      (println! ("Test generate-pop size passed"))
      (println! ("Test generate-pop size failed"))
    )
)

(= (Generation $n $pop $pop-size $top)
  (let* (
      ($topN (evaluate $pop))                     
      ($dummy1 (println! ("Top " $top " are " $topN))) 
    )
    (if (== $n 0)
      (let* (
          ($best (car-atom $topN)) 
        )
        (println! ("Best individual:" $best)) 
      )
      (let* (
          ($new-pop (generate-pop $pop-size $topN)) 
          ($dummy2 (println! ("New population:" $new-pop)))
        )
        (Generation (- $n 1) $new-pop $pop-size $top) 
      )
    )
  )
)

!(Generation generations (create-population population-size) population-size top)