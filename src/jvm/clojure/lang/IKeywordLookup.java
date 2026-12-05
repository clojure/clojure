/**
 *   Copyright (c) Rich Hickey. All rights reserved.
 *   The use and distribution terms for this software are covered by the
 *   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
 *   which can be found in the file epl-v10.html at the root of this distribution.
 *   By using this software in any fashion, you are agreeing to be bound by
 * 	 the terms of this license.
 *   You must not remove this notice, or any other, from this software.
 **/

/* rich Oct 31, 2009 */

package clojure.lang;

public interface IKeywordLookup{
ILookupThunk getLookupThunk(Keyword k);

default IFn getLookupFn(Object k){
    ILookupThunk t = getLookupThunk((Keyword) k);
    if(t == null){
        return getNonFieldFn();
    }
    return getFieldFn(t);
}

private static AFn getFieldFn(ILookupThunk t){
    return new AFn(){
        public Object invoke(Object m, Object k){
            return t.get(m);
        }
        public Object invoke(Object m, Object k, Object nf){
            return t.get(m);
        }
    };
}

private static AFn getNonFieldFn(){
    return new AFn(){
        public Object invoke(Object m, Object k){
                return RT.get(m, k);
        }
        public Object invoke(Object m, Object k, Object nf){
                return RT.get(m, k, nf);
        }
    };
}
}
