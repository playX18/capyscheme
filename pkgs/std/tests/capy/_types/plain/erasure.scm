(library (erasure)
  (export add maybe-first origin-x run count-to)
  (import (rnrs) (capy types))

                 

                                     
                            
                                                          

                                 
  (define (add a b) (fx+ a b))

                                                   
  (define (maybe-first l) (if (null? l) #f (car l)))

                    
  (define origin-x      0        )

                          
  (define (run n)
                  
    (define acc       n        )
                                
                    
    (define seen 0)
    (let loop ([i 0] [acc acc])
      (if (< i n) (loop (+ i 1) (add acc i)) acc)))

                                                            
  (define (count-to n . rest)
    (values n (if (null? rest) 0 (car rest)))))
